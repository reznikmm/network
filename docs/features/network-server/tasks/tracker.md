# Tracker — network-server

Update Status and Step after each implementation step. Record a blocking reason in Step when blocked.

| # | Task | Layer | Owner | Estimate | Blocked by | Status | Step |
|---|---|---|---|---|---|---|---|
| T1 | [Map EADDRINUSE in the shared converter](address-in-use.md) | domain | TBD lead | 3h | — | done | COMMIT |
| T2 | [Adopt accepted descriptors into established connections](adopt.md) | infra | TBD lead | 5h | — | done | COMMIT |
| T3 | [Bind Linux listening and nonblocking accept operations](bindings.md) | infra | TBD lead | 5h | T1 | done | COMMIT |
| T4 | [Register level-triggered input for listening sockets](poll-mode.md) | infra | TBD lead | 4h | T3 | done | COMMIT |
| T5 | [Implement private listening socket ownership](listening-sockets.md) | infra | TBD lead | 6h | T4 | done | COMMIT |
| T6 | [Represent slot ownership and release each variant at shutdown](slot-lifecycle.md) | domain | TBD lead | 7h | T5 | done | COMMIT |
| T7 | [Register servers and transfer ownership only on success](listen.md) | ports | TBD lead | 6h | T6 | done | COMMIT |
| T8 | [Drain existing events before slot reuse](event-phases.md) | app | TBD lead | 4h | T7 | done | COMMIT |
| T9 | [Dispatch admission and failures through the matching server](admission.md) | app | TBD lead | 7h | T2, T8 | done | COMMIT |
| T10 | [Exercise admission failures and mixed shutdown](failure-paths.md) | tests | TBD lead | 6h | T9 | done | COMMIT |
| T11 | [Build the standalone SPARK echo server](echo-example.md) | app | TBD lead | 7h | T9 | done | COMMIT |
| T12 | [Verify shared Manager echo and half-close ordering](shared-echo.md) | tests | TBD lead | 6h | T9 | done | COMMIT |
| T13 | [Measure descriptor lifetime and overload recovery](recovery.md) | tests | TBD lead | 5h | T12 | done | COMMIT |
| T14 | [Record Silver, regression and security evidence](verification.md) | docs | TBD lead | 5h | T10, T11, T13 | done | COMMIT |
| T15 | [Verify reset isolation](reset-isolation.md) | tests | lead | — | T14 | done | COMMIT |
| T16 | [Verify progress during accept failures](accept-progress.md) | tests | lead | — | T14 | done | COMMIT |
| T17 | [Report fatal echo server errors](echo-errors.md) | app | lead | — | T14 | done | COMMIT |
| T18 | [Document the listener factory contract](factory-contract.md) | docs | lead | — | T17 | done | COMMIT |

**Total** 18 tasks including review follow-ups.
