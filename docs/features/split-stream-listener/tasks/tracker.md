# Tracker — split-stream-listener

> Status of every task in the epic. `implement` updates **Status** and **Step** after every
> subagent it runs (and commits them with the task), so this table shows where the run is right now.
> Status: `todo` · `in_progress` · `blocked` · `review` · `done`.
> Step: `SELECT` · `RED` · `GREEN` · `REFACTOR` · `GATE` · `REVIEW` · `COMMIT` (`—` before the task starts).
> A `blocked` row carries its reason in Step, e.g. `GATE — lint red after 3 retries`.

| # | Task | Layer | Owner | Estimate | Blocked by | Status | Step |
|---|---|---|---|---|---|---|---|
| T14 | [Check the five stream primitives in isolation](stream-role.md) | tests | TBD lead | 2h | — | done | COMMIT |
| T15 | [Separate the listener interfaces and dispatch to two owners](manager-dispatch.md) | app | TBD lead | 8h | — | done | COMMIT |
| T16 | [Remove TCP diagnostic views and retain event causes](tcp-query.md) | domain | TBD lead | 5h | T15 | done | COMMIT |
| T17 | [Split runtime test listeners and record callback identities](test-consumers.md) | wiring | TBD lead | 8h | T16 | done | COMMIT |
| T18 | [Migrate the TCP client and echo server to separate objects](examples.md) | wiring | TBD lead | 5h | T17 | done | COMMIT |
| T19 | [Check twelve required callbacks and three typed boundaries](role-checks.md) | tests | TBD lead | 6h | T18, T14 | done | COMMIT |
| T20 | [Publish a compilable listener migration in the README](migration-guide.md) | docs | TBD lead | 4h | T19 | done | COMMIT |
| T21 | [Trace both diagnostic orders through socket release](diagnostic-orders.md) | tests | TBD lead | 5h | T20 | done | COMMIT |
| T22 | [Check shared causes and isolation across slot reuse](isolation.md) | tests | TBD lead | 5h | T20 | done | COMMIT |
| T23 | [Trace outgoing ownership and pending cancellation](startup.md) | tests | TBD lead | 5h | T20 | done | COMMIT |
| T24 | [Exercise admission failures and fresh listener pairs](acceptance.md) | tests | TBD lead | 6h | T20 | done | COMMIT |
| T25 | [Verify half-close and established shutdown for both origins](half-close.md) | tests | TBD lead | 6h | T21, T24 | done | COMMIT |
| T26 | [Repeat Silver analysis and review ownership and isolation](proof-review.md) | tests | TBD lead | 6h | T22, T23, T25 | done | COMMIT |

**Total** 13 tasks, 71 person-hours.
