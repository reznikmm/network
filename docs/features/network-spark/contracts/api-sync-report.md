---
status: Draft
owner: "Max Reznik"
updated_at: "2026-12-12"
feature_size: "S"
contract: public-api.md
---

# API sync report — network-spark

Contract form: `contracts/public-api.md` (surface `library-sdk`, read from `sad.md` frontmatter `target_surfaces`). No OpenAPI and no `events.md`: the feature has no HTTP surface and no asynchronous messages between processes; Listener callbacks are part of the Ada API (§7 of the contract).

**Inputs read:** `spec.md` (found), `sad.md` §4/§5/§6/§8 (found, eight flows), ADR-0001…0007 (ADR-0005 Deprecated, not used), `CONTEXT.md` (repo root; terms used verbatim: Listener, Manager, Stream, Context, Error kind). `data-model.md`: absent. That is a **legal skip**: the library has no data store, `sad.md` §6 notes say «nothing for `data-model` to index», there are no staged migrations and the spec introduces no persistent entity. There is no existing schema either, so every origin below points to the spec, the SAD or an ADR.

**Size + route:** S + quick (from `.size` / `.route`).

**Reconcile 2026-12-12.** Upstream changed after the first pass: spec US-02, AC-04, AC-05 (readiness at least once per transition, extra ones allowed) and AC-08a (close input without discard), sad.md §1, §6 flows 2 and 5, §8, §11, §12, ADR-0004 (amended) and the new ADR-0007. Re-derived: `Close_Input` `Post'Class` (no longer `Is_Input_Closed`), contract §4 rules, §7 readiness rule, new «After `Close_Input`» rule, `Input_Closed` error table. The old `Close_Input` row disagreed with the new model; that was the drift OQ-3 had saved, now resolved (R7). `contract_version` not bumped.

**Reconcile 2026-12-12 (flow 8).** Upstream changed after R13: sad.md §6 gained flow 8 (Initialize opens the Manager or fails), which resolves OQ-2; flow 6 changed only in punctuation. No field disagrees with the new flow: its precondition (closed, no Listener) is `Initialize.Pre`, its postcondition (open iff no error, no Listener held) is `Initialize.Post`, and «the client may call Initialize again» follows from `Post` satisfying `Pre` after a failure. Re-derived: `Initialize` comment (no descriptor left open after a failure), contract §8 rows and sources, OQ-2 closed (R14). `contract_version` not bumped.

## A. Field origins

One row per public declaration element. Confidence: **high** = named or fixed by an input; **medium** = derived from an input (name, type or value not stated there); **low** = inferred from a sequence message only.

### `Network.Errors`

| schema_path | origin | confidence |
|---|---|---|
| `Error_Kind` (7 literals) | spec AC-09 closed set; sad.md §8 mapping table | high |
| `Operating_System_Code` | spec US-04, AC-02 (code 0), AC-09 (code preserved); range `0 .. 2**31-1` derived from errno being a non-negative C `int` | medium |
| `Error.Kind`, `Error.Code` | spec US-04 «Error kind with the operating-system error code» | high |
| `Optional_Error` / `No_Error` | spec AC-05 (input closed «no error for a graceful end»), AC-01 («without an error»); representation chosen by the owner, `api` stage 2026-12-12 | medium |
| `Description (Kind) return String`, `Post => 'Length > 0` | spec US-04, AC-10 | high |

### `Network.Streams`

| schema_path | origin | confidence |
|---|---|---|
| `Stream` limited interface | ADR-0002 | high |
| `Is_Input_Closed`, `Is_Output_Closed` | sad.md §6 flow 2 rule (names given there) | high |
| `Read.Data`, `Read.Last` | spec AC-05 (bytes already available, number of bytes only); `Last` encoding from the prototype `Network.Streams`; `in out` forced by SPARK initialisation of `out` arrays (sketch, 2026-12-12) | medium |
| `Write.Data`, `Write.Last` | spec AC-04; `Last` encoding from the prototype | medium |
| `Read`/`Write` `Pre'Class` (direction open) | sad.md §6 flow 2 rule («no "can write, write, precondition failed"») | high |
| `Read`/`Write` `Pre'Class` (`Data'First > Offset'First`) | derived: `Last = Data'First - 1` must be representable | medium |
| `Read`/`Write` `Post'Class` (closed state unchanged) | sad.md §6 flow 2 rule; sad.md §8 «Stream state stability» | high |
| `Close_Output`, `Close` + `Post'Class` | spec AC-08a; sad.md §6 flow 5 («the postcondition of the operation») | high |
| `Close_Input` + `Post'Class` (both closed states unchanged) | spec AC-08a («the input direction stays open until input closed is delivered»); ADR-0007 («`Is_Input_Closed` stays false»); sad.md §6 flow 2 rule, §8 «Stream state stability»; reconcile 2026-12-12, sketch 8 of 8 | high |
| `Global => null` on every primitive | ADR-0003; sad.md §8 «Global state» | high |

### `Network.Generic_Managers`

| schema_path | origin | confidence |
|---|---|---|
| generic formal `Context (<>) is limited private` | spec §1 ¶4 (no formal subprograms), US-05; ADR-0006 (Context fixed before Manager); kind `(<>) limited private` chosen as the most general | medium |
| `Listener` limited interface | ADR-0001; sad.md §4 choice 1 | high |
| all seven callbacks abstract | owner decision, `api` stage 2026-12-12 (GNAT RM 6.1.1 rejects inherited null primitives with `Pre'Class`) | high |
| `Listener_Access` (owning, pool-specific) | ADR-0001 | high |
| `Connected (Self, Stream, Context)` + `Pre'Class` both open | spec US-01, AC-01; CONTEXT.md event list; sad.md §6 flow 1 | high |
| `Rejected (Self, Error, Context)` | spec AC-03; sad.md §6 flows 4, 7 | high |
| `Can_Read`, `Can_Write` + `Pre'Class` | spec US-02, AC-06; sad.md §6 flow 1 | high |
| Readiness rule (at least once per transition, extra allowed) | spec US-02, AC-04, AC-05; sad.md §8 «Event processing»; ADR-0004 (amended) | high |
| «After `Close_Input`» rule (`Can_Read` set by the Manager, `Input_Closed` after a zero-byte read) | spec AC-08a, AC-18; sad.md §6 flow 5, §11; ADR-0007 | high |
| `Input_Closed`, `Output_Closed (…, Error : Optional_Error, …)` + `Pre'Class` | spec US-03, AC-05, AC-06, AC-07; sad.md §6 flows 2, 5, 7 | high |
| `Closed (Self, Context)` without a Stream | spec AC-06 (last event); sad.md §6 flows 1, 2, 5, 7 show no Stream use; leaving the Stream out keeps any reference to a released connection impossible (spec §2) | medium |
| `Free` | ADR-0001 (caller keeps the Listener on error); spec AC-02, AC-02b; needed for a leak-free client proof (spec AC-13) | medium |
| `Manager (Capacity : Positive)` | ADR-0001 («capacity is the Manager's discriminant»); subtype `Positive` chosen here | medium |
| `Is_Open` | ADR-0006; sad.md §8 «Manager lifecycle» | high |
| `Open_Manager` subtype (`Dynamic_Predicate => Is_Open`) | ADR-0006 rule «Connect, event processing and Shutdown require `Is_Open`»; form chosen by the owner, `api` stage 2026-12-12, to avoid repeating `Is_Open` in `Pre`/`Post` (sketch: 33 of 33 proved) | high |
| `Holds_Listeners` | ADR-0001 negative consequence (proof tool reports a possible leak without an explicit release); needed for the client leak proof (sketch, 2026-12-12) | medium |
| `Maximum_Timeout` | sad.md §8 «Event processing» (name and precondition); value derived from `epoll_wait`'s `int` milliseconds | medium |
| `Initialize (Self, Error)` + `Pre`/`Post` | ADR-0006 option 1; sad.md §6 flow 8 (pre- and postcondition notes) | high |
| `Connect (Self, Address, Listener, Error)` | spec US-01, AC-01, AC-02, AC-02b, AC-03; sad.md §4 choice 1, §6 flow 3 | high |
| `Connect.Post` (Listener `null` iff no error; Invalid_Address ⇒ code 0) | ADR-0001; spec AC-02 | high |
| `Process_Events (Self, Context, Timeout)` + `Pre` | spec AC-17; sad.md §8 «Event processing» | high |
| `Shutdown (Self, Context)` + `Post` | spec AC-18; ADR-0006; sad.md §6 flow 7 | high |
| `Global => null` on Manager operations | ADR-0003; spec US-05 | high |
| private children `Addresses`, `Linux`, `Polls`, `Connections` | sad.md §5; visibility chosen by the owner, `api` stage 2026-12-12 | high |
| `pragma Pure` (`Network`, `Errors`, `Streams`), `pragma Preelaborate` (every other unit), `Manager` `Preelaborable_Initialization` | owner, `api` stage 2026-12-12; ADR-0003 (amended: direct libc imports); sad.md §5 categorization; sketch compiled and proved | high |

### `Network.Proof_Instantiation`

| schema_path | origin | confidence |
|---|---|---|
| `Arbitrary_Context`, private instantiation `Managers` | spec US-07, N1; sad.md §5, §12 | high |

No **low** rows.

## B. Drift findings

1. **Operation ↔ data model** *(core)* — ✓. No data model and no schema (legal skip, above). Fallback: every public operation maps to a §4 user story: `Initialize`, `Shutdown` → US-03 (AC-18) and US-01 (precondition of Connect); `Connect` → US-01; `Read`, `Write`, `Can_Read`, `Can_Write` → US-02; close operations and end events → US-03; `Network.Errors` → US-04; the `Context` parameters → US-05; contracts and `Global => null` → US-06; `Network.Proof_Instantiation` → US-07.
2. **Error code ↔ repo error definition** *(core)* — ✓ with a note. No error registry in the repo yet (`source/` holds only `network.ads`). `Network.Errors.Error_Kind` is the contract's proposal; it matches the closed set of spec AC-09 literally and the errno mapping of sad.md §8. Reconcile when `Network.Errors` and `Network.Linux` are written.
3. **Validation ↔ constraint** *(core)* — ✓.
   - Address grammar (spec AC-02) is checked inside `Connect` and returned as `Invalid_Address` with code 0, not expressed as a precondition, because the spec requires an error value. `Connect.Post` pins code 0.
   - `Timeout in 0.0 .. Maximum_Timeout` matches sad.md §8 literally.
   - `Capacity : Positive`: the only constraint in the inputs is «fixed when the Manager is created» (spec §1, ADR-0001).
   - No conflicts, so the stricter-value rule was not needed.
4. **Contract ↔ sequence** *(supporting)* — two sequence gaps, both saved as Open Questions with `sequences` as owner:
   - **OQ-1:** a failed `epoll_wait` in `Process_Events` has no branch in flow 6. The owner chose to treat it as «no kernel events» (contract §5, §8). Resolved 2026-12-12: flow 6 has the `EINTR` branch (R9).
   - **OQ-2:** a failed `Initialize` has no branch (flow 1 shows only success; ADR-0006 and sad.md §8 describe the outcome). Resolved 2026-12-12: flow 8 (R14).

   Every `alt` branch of flows 2, 3, 4, 5, 6, 7 and 8 has a row in contract §7 or §8. No orphan sequence. Flow 5 after the reconcile: close input → §4 rule + «After `Close_Input`» rule; its inner `alt` (a read returned zero bytes / the Listener stopped early) → the same rule; close output and close → §4 rules and the end-event rule.

### Back-feed (coverage cross-check)

| Spec item | Contract element |
|---|---|
| AC-01 | `Connect` success row; `Connected` |
| AC-02 | `Connect` grammar rule, `Invalid_Address` row, `Post` code 0, Listener kept |
| AC-02b | `Connect` rows «no free slot», «no free descriptor», «connect failure at once», «epoll watch limit» |
| AC-03 | `Connect` «connect failure at once» row; `Rejected`; terminal rule |
| AC-04 | `Write` + its rules; readiness rule (§7) |
| AC-05 | `Read` + its rules; readiness rule (§7); `Input_Closed` error table |
| AC-06 | event grammar and rules (§7) |
| AC-07 | `Input_Closed`/`Output_Closed` with `Reset` (§7) |
| AC-08, AC-08a | close operations and their §4 rules; «After `Close_Input`» rule (§7); `Close_Output` → `Output_Closed` → `Closed` |
| AC-09 | `Error_Kind`, `Operating_System_Code` (`Other` keeps the code) |
| AC-10 | `Description` |
| AC-11 | `Context` parameters; Context rule (§7) |
| AC-13 | `Global => null`, `Free`, `Holds_Listeners`, usage example (§9) |
| AC-14 | private `Network.Linux` (trusted-contract list); `Network.Proof_Instantiation` |
| AC-15 | Accept: testsuite scenario, no extra public element (uses the operations above) |
| AC-16 | no re-entrancy rule (§7) |
| AC-17 | `Process_Events`; «callbacks only inside» rule |
| AC-18 | `Shutdown`; Shutdown rules (§7) |
| US-08, N3, N4, N5, N6 | Accept: testsuite or CI measurements; no public element beyond the above |

Every public operation maps to a user story and at least one AC; every AC is covered, or accepted as a testsuite-only item.

## Resolutions (4-state)

| # | Finding | Resolution |
|---|---|---|
| R1 | How to report «no error» without an eighth Error kind | Fix the contract: `Optional_Error` (owner, 2026-12-12) |
| R2 | Failed `epoll_wait` has no outcome (no error output, no §6 branch) | Fix the contract (treat as no events) + Save-as-OQ OQ-1, owner `sequences` |
| R3 | Visibility of internal units | Fix the contract: private children (owner, 2026-12-12) |
| R4 | GNAT rejects inherited null callbacks with `Pre'Class` from an interface | Fix the contract: `limited interface` kept, all seven callbacks abstract (owner, 2026-12-12); ADR-0001 unchanged |
| R5 | Failed `Initialize` has no §6 branch | Save-as-OQ OQ-2, owner `sequences`. **Resolved upstream** (sad.md flow 8, R14) |
| R7 | `Close_Input` drops input that has already arrived; the owner prefers `Input_Closed` after all input data is read (2026-12-12) | Save-as-OQ OQ-3, owner `specify` (AC-08a), then `design` (§8) and `sequences` (flow 5). **Resolved upstream** (spec AC-08a, ADR-0007); the contract followed in the reconcile of 2026-12-12 (R8) |
| R8 | Reconcile: `Close_Input` `Post'Class` stated `Is_Input_Closed`, which ADR-0007 contradicts; the readiness rule said «one per transition» | Fix the contract: `Close_Input` keeps both closed states; readiness «at least once», extra allowed; new «After `Close_Input`» rule |
| R9 | OQ-1: is a failed `epoll_wait` an abnormal case? Only `EINTR` can happen while the Manager is open, and it is ordinary (signals, stop and continue) | Fix upstream (owner): `EINTR` branch in sad.md flow 6 and §8; contract §5 rule, §8 row, `Process_Events` comment («may return before `Timeout`») |
| R10 | `Network.Streams` depends only on `Ada.Streams` | Fix the contract: `pragma Pure` (owner, 2026-12-12; sketch compiles and proves) |
| R11 | Discriminant check of `Error : out Optional_Error` in `Initialize` and `Connect` unproved when the actual is constrained (sketch, 2026-12-12) | Fix the contract: `not Error'Constrained` in both `Pre` (owner, 2026-12-12) |
| R12 | `type Context;` (formal incomplete): GNAT rejects untagged; `is tagged` works but forces a tagged Context, a separate Listener package, `Pre'Class` in client code, and weakens ADR-0006 | Accept: keep `type Context (<>) is limited private` (owner, 2026-12-12) |
| R13 | `Preelaborate` for `Generic_Managers` and `Preelaborable_Initialization` for `Manager` are illegal while `Network.Linux` uses `GNAT.Sockets.Thin` (not preelaborated; a copy does not compile without most of `GNAT.Sockets`) | Fix upstream (owner): ADR-0003 amended to direct libc imports, sad.md §4, §5, §9, §11; then the contract: categorization in §2, §5, §6 |
| R14 | Reconcile: sad.md flow 8 adds the failing `Initialize` | Fix the contract: OQ-2 closed, §8 `Initialize` rows cite flow 8 and state that no descriptor stays open, `Initialize` comment; `Pre`/`Post` unchanged |
| R6 | Flow warning «set but not used» on the final `Shutdown` of a local Manager, against spec AC-13/N1 | Accept: usage rule in contract §5 (keep the Manager in an outer scope); the example in §9 proves with no warning |

Core points 1–3: ✓. No unresolved core finding.

## Notes for `tasks`

- `Network.Linux` must also carry a trusted contract for `epoll_wait` that allows failure (spec AC-14); `Process_Events` maps that failure to «no kernel events».
- `Network.Linux` body: libc imports with `Import`, `Convention => C`; `errno` through `GNAT.OS_Lib.Errno`; a `sockaddr_in` record with a representation clause whose size is checked against `System.OS_Constants.SIZEOF_sockaddr_in` (ADR-0003). Its body must also obey preelaboration (no library-level variable with non-static initialisation).
- `Close_Input` needs no new kernel call (ADR-0007): `shutdown` is already bound for `Close_Output`. `Network.Connections` keeps «input close requested» in the slot; the Manager sets pending `Can_Read` after the callback that called `Close_Input` when no `Input_Closed` is pending.
- The legality sketch (contract §1) caught three things that the implementation must keep:
  - `Free` is declared after every Listener primitive;
  - `'Old` sits outside `and then`;
  - a class-wide postcondition must not use `Data'First - 1`.
- `sad.md` §12 lists «Slot», «Open Manager», «Pending event», «Proof instantiation» and «Trusted-contract list» as glossary candidates. The contract uses them only in comments; `/sdd:glossary` can add them.
