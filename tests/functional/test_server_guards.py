"""
Server guard-rail tests: query depth limit, query complexity limit, Prometheus metrics.

These exercise behaviour of the Node *server* package (graphql-depth-limit,
graphql-query-complexity plugin, apollo-metrics + prom-client), which is what
the dependency / Node upgrades touch. They do NOT depend on chain data, so they
run unchanged against mainnet and preprod (`CARDANO_NETWORK=...`).

Server defaults (packages/server/src/config.ts + docker-compose.yml):
  * QUERY_DEPTH_LIMIT   -> defaults to 10, always on.
  * MAX_QUERY_COMPLEXITY -> OFF unless set.
  * PROMETHEUS_METRICS   -> OFF unless set to `true` (also needs TRACING=true).

So the complexity and metrics tests SKIP when the feature is off. To make them
FAIL instead (so an upgrade that silently disables a feature is caught), run the
stack with the feature enabled and set:

  EXPECT_QUERY_COMPLEXITY_LIMIT=true   # fail if no complexity limit is enforced
  EXPECT_PROMETHEUS_METRICS=true       # fail if /metrics is not served
  EXPECT_QUERY_DEPTH_LIMIT=<n>         # depth limit the server is configured with (default 10)
"""

from __future__ import annotations

import math
import os
import re

import httpx
import pytest


pytestmark = [pytest.mark.server_guards]


def _flag(name: str) -> bool:
    return os.environ.get(name, "").lower() in ("1", "true", "yes")


def _skip_or_fail(strict: bool, reason: str):
    if strict:
        pytest.fail(reason)
    pytest.skip(reason)


# ---------------------------------------------------------------------------
# Query depth limit
# ---------------------------------------------------------------------------

DEPTH_LIMIT = int(os.environ.get("EXPECT_QUERY_DEPTH_LIMIT", "10"))


def _nested_blocks_query(levels: int) -> str:
    """`{ blocks(limit:1) { previousBlock { previousBlock { ... hash } } } }`.

    Schema-valid on every network (Block.previousBlock: Block), so any rejection
    comes from the depth rule, not from validation of the shape.
    """
    inner = "hash"
    for _ in range(levels):
        inner = f"previousBlock {{ {inner} }}"
    return f"{{ blocks(limit: 1) {{ {inner} }} }}"


@pytest.mark.negative
@pytest.mark.pr
def test_query_deeper_than_limit_is_rejected(client):
    """A query nested well beyond the limit must be rejected by the depth rule."""
    query = _nested_blocks_query(DEPTH_LIMIT + 5)
    resp = client.execute(query)
    assert resp.errors, (
        f"expected a depth-limit error for a {DEPTH_LIMIT + 5}-level query, "
        f"got data: {str(resp.json_body)[:200]}"
    )
    assert any("depth" in (e.get("message") or "").lower() for e in resp.errors), (
        f"error should mention operation depth: {resp.errors}"
    )
    assert not resp.data or resp.data.get("blocks") is None, (
        "a rejected query must not return data"
    )


@pytest.mark.pr
def test_query_within_limit_is_accepted(client):
    """Control: a shallow-but-nested query below the limit still executes."""
    query = _nested_blocks_query(max(DEPTH_LIMIT - 4, 1))
    resp = client.execute(query)
    assert resp.status_code == 200
    assert not resp.errors, f"query below the depth limit was rejected: {resp.errors}"
    assert resp.data["blocks"], "expected at least one block"


# ---------------------------------------------------------------------------
# Query complexity limit
# ---------------------------------------------------------------------------

# Many aliased genesis selections (static data, resolved instantly even when no limit
# is set; cardanoDbMeta would hit cardano-node once per alias). __typename cannot be
# used: graphql-query-complexity gives introspection fields no cost, so such a query
# never trips the limit. Kept around 47 KB so it stays below the default 100 KB JSON
# body limit.
_COMPLEXITY_PROBE_FIELDS = 1500


def _complex_query() -> str:
    body = " ".join(
        f"a{i}:genesis{{shelley{{systemStart}}}}" for i in range(_COMPLEXITY_PROBE_FIELDS)
    )
    return f"{{ {body} }}"


@pytest.mark.negative
def test_query_over_complexity_limit_is_rejected(client):
    resp = client.execute(_complex_query())
    errors = resp.errors
    if not any("too complex" in (e.get("message") or "").lower() for e in errors):
        _skip_or_fail(
            _flag("EXPECT_QUERY_COMPLEXITY_LIMIT"),
            "no complexity limit enforced (MAX_QUERY_COMPLEXITY unset, or higher than "
            f"{_COMPLEXITY_PROBE_FIELDS}). Response: {str(resp.json_body)[:200]}",
        )
    message = next(
        e["message"] for e in errors if "too complex" in e["message"].lower()
    )
    assert re.search(r"Maximum allowed complexity:\s*\d+", message), (
        f"error should state the maximum allowed complexity: {message}"
    )


def test_simple_query_passes_complexity_limit(client):
    """Control: an ordinary small query is never blocked by the complexity limit."""
    resp = client.execute("{ cardanoDbMeta { initialized syncPercentage } }")
    assert not resp.errors, f"simple query rejected: {resp.errors}"
    assert resp.data["cardanoDbMeta"]["initialized"] is True


# ---------------------------------------------------------------------------
# Prometheus metrics
# ---------------------------------------------------------------------------

_SAMPLE_RE = re.compile(r"^([a-zA-Z_:][a-zA-Z0-9_:]*)(\{.*\})?\s+(\S+)(\s+-?\d+)?$")


def _fetch_metrics(graphql_url: str) -> httpx.Response:
    return httpx.get(f"{graphql_url.rstrip('/')}/metrics", timeout=30)


def _parse_samples(text: str) -> dict[str, float]:
    """Sum sample values by metric name; raise AssertionError on malformed lines."""
    totals: dict[str, float] = {}
    for line in text.splitlines():
        if not line.strip() or line.startswith("#"):
            continue
        m = _SAMPLE_RE.match(line)
        assert m, f"line is not valid Prometheus exposition format: {line!r}"
        try:
            value = float(m.group(3))
        except ValueError:
            raise AssertionError(f"non-numeric sample value in line: {line!r}")
        if not math.isnan(value) and not math.isinf(value):
            totals[m.group(1)] = totals.get(m.group(1), 0.0) + value
    return totals


def _require_metrics(graphql_url: str) -> httpx.Response:
    resp = _fetch_metrics(graphql_url)
    # Without PROMETHEUS_METRICS the route does not exist; the Apollo server then
    # treats GET /metrics as a GraphQL GET and answers 400 ("GET query missing."),
    # while a bare express app would answer 404. Both mean "not served".
    if resp.status_code in (400, 404):
        _skip_or_fail(
            _flag("EXPECT_PROMETHEUS_METRICS"),
            "/metrics not served (server needs PROMETHEUS_METRICS=true and TRACING=true)",
        )
    return resp


def test_metrics_endpoint_serves_prometheus_text(graphql_url):
    resp = _require_metrics(graphql_url)
    assert resp.status_code == 200, f"unexpected HTTP {resp.status_code}"
    assert resp.headers.get("content-type", "").startswith("text/plain"), (
        f"unexpected content-type: {resp.headers.get('content-type')}"
    )
    body = resp.text
    # prom-client >= 13 made register.metrics() async; sending the un-awaited
    # Promise would produce a body like "{}" / "[object Promise]".
    assert "[object" not in body and body.strip() not in ("", "{}"), (
        f"/metrics body is not a metrics payload: {body[:200]!r}"
    )
    assert "# TYPE" in body, "no '# TYPE' lines: not Prometheus exposition format"
    _parse_samples(body)  # validates every sample line


def test_metrics_count_graphql_requests(client, graphql_url):
    """apollo-metrics must record traffic: its series grow after we send queries."""
    resp = _require_metrics(graphql_url)
    assert resp.status_code == 200

    def graphql_series_total() -> tuple[float, list[str]]:
        samples = _parse_samples(_fetch_metrics(graphql_url).text)
        names = [n for n in samples if re.search(r"apollo|graphql", n, re.I)]
        return sum(samples[n] for n in names), names

    before, names = graphql_series_total()
    assert names, (
        "no apollo/graphql metric series exposed; the apollo-metrics plugin is not "
        "wired up"
    )
    for _ in range(3):
        assert not client.execute("{ cardanoDbMeta { initialized } }").errors
    after, _ = graphql_series_total()
    assert after > before, (
        f"apollo/graphql metric totals did not increase after 3 queries "
        f"({before} -> {after}); series: {sorted(names)}"
    )
