# Cross-instance comparison queries

One query per top-level `Query` root, built so the response is **stable** — the
same inputs return the same bytes on any correctly-behaving instance. That is
what makes them usable two ways:

1. `functional/` — live response vs the captured `expected` (regression against
   this instance's recorded state).
2. `multi_instance/` — live response from two endpoints, diffed against each
   other (`--compare-url=...`). This is the mode for validating a new
   implementation of the schema.

## Stability rules

* **List roots** — `order_by` ascending on server-validated sort keys plus a
  small `limit`. Ascending order means new rows append *after* the captured
  window, so the first N rows stay fixed as the chain grows.
* **Aggregates** — bounded with `where` (block/epoch ceiling). An unbounded
  count grows forever and would fail on every run.
* **Sort keys are verified against the server, not the schema.** Several keys
  the schema advertises crash cardano-graphql 9.0.2, so each candidate was
  probed and only working ones are used. See "Known 9.0.2 bugs" below.
* **Volatile roots** (`ada`, `cardanoDbMeta`) keep only the immutable parts;
  moving fields are listed in the golden's `ignore_paths`.
* **Nested lists are not selected.** Fields like `Block.transactions` accept no
  `order_by` at the nested level, so their row order is not guaranteed.

## Known 9.0.2 bugs found while building these

These are server-side defects, not query mistakes. Each one is worked around
here and worth fixing upstream:

| Path | Symptom |
|---|---|
| `Committee.committeeMembers` (nested) | `Expected Iterable, but did not find one` |
| `CommitteeHash_order_by.view` / `.hasScript` | `Cannot read properties of undefined (reading 'type')` |
| `DrepHash_order_by.hasScript` | same |
| `Delegation_order_by.stakePoolHash` / `.stakePoolId` | same |
| `Transaction_order_by.withdrawals` | same |
| `GovActionProposal_bool_exp.transaction` | same |
| `StakePool_bool_exp.registrationTransaction` | same |
| `Delegation.stakePoolHash` / `.stakePoolId` | non-nullable field resolves to `null` |

## Roots with no preprod data

No golden exists for these — they return empty on this instance, so a golden
would assert nothing:
`committeeDeRegistration`, `offChainVoteData`, `offChainVoteAuthor`,
`offChainVoteReference`, `offChainVoteGovActionData`.

The `offChainVote*` family is empty because db-sync is not running with
off-chain metadata fetching enabled — 3,641 DRep registrations carry anchor
URLs but no fetched content.

## Running

```bash
# regression against captured goldens
CARDANO_NETWORK=preprod uv run pytest functional/ -v

# compare two instances
CARDANO_NETWORK=preprod GRAPHQL_URL=http://instance-a:3100 \
  uv run pytest multi_instance/ --compare-url=http://instance-b:3100 -v
```
