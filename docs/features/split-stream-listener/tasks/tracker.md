# Tracker — split-stream-listener

> Status of every task in the epic. `implement` updates **Status** and **Step** after every
> subagent it runs (and commits them with the task), so this table shows where the run is right now.
> Status: `todo` · `in_progress` · `blocked` · `review` · `done`.
> Step: `SELECT` · `RED` · `GREEN` · `REFACTOR` · `GATE` · `REVIEW` · `COMMIT` (`—` before the task starts).
> A `blocked` row carries its reason in Step, e.g. `GATE — lint red after 3 retries`.

| # | Task | Layer | Owner | Estimate | Blocked by | Status | Step |
|---|---|---|---|---|---|---|---|
| T1 | [Define the five stream events and compile a protocol extension](stream-role.md) | ports | TBD lead | 4h | — | done | COMMIT |
| T2 | [Implement both TCP diagnostic views on Connection](tcp-query.md) | domain | TBD lead | 6h | — | done | COMMIT |
| T3 | [Transfer typed listeners and scope diagnostics in Deliver](manager-dispatch.md) | app | TBD lead | 8h | T1, T2 | done | COMMIT |
| T4 | [Migrate the runtime suite to shared listener instances](test-consumers.md) | wiring | TBD lead | 6h | T3 | done | COMMIT |
| T5 | [Migrate the TCP client and echo server](examples.md) | wiring | TBD lead | 4h | T4 | done | COMMIT |
| T6 | [Check both ownership boundaries at compile time](role-checks.md) | tests | TBD lead | 4h | T5 | done | COMMIT |
| T7 | [Exercise independent failures through descriptor release](diagnostic-orders.md) | tests | TBD lead | 5h | T5 | done | COMMIT |
| T8 | [Verify shared causes and isolation across streams and reuse](isolation.md) | tests | TBD lead | 6h | T5 | done | COMMIT |
| T9 | [Trace outgoing transfer, rejection and pending shutdown](startup.md) | tests | TBD lead | 5h | T5 | done | COMMIT |
| T10 | [Trace fresh factory products and serialized callbacks](acceptance.md) | tests | TBD lead | 5h | T5 | done | COMMIT |
| T11 | [Verify readiness after either half-close](half-close.md) | tests | TBD lead | 4h | T7, T10 | done | COMMIT |
| T12 | [Document and compile the migration examples](migration-guide.md) | docs | TBD lead | 3h | T5 | done | COMMIT |
| T13 | [Verify Silver proof and record the security review](proof-review.md) | tests | TBD lead | 5h | T6, T8, T9, T11, T12 | todo | — |

**Total** 13 tasks, 65 person-hours.
