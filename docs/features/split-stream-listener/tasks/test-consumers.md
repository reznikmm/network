---
id: "T4"
title: "Migrate the runtime suite to shared listener instances"
layer: "wiring"
deps: ["T3"]
acs: ["AC-10"]
dod: "The migrated testsuite passes including end-to-end and stress scenarios."
files_hint: ["source/network-generic_managers.ads", "testsuite/src/example_clients.ads", "testsuite/src/example_clients.adb", "testsuite/src/server_scenarios.adb", "testsuite/src/test_managers.adb", "testsuite/src/test_closes.adb", "testsuite/src/test_failures.adb", "testsuite/src/test_stress.adb"]
status: "done"
blocks: ["T5"]
owner: "TBD lead"
estimate: "6h"
context_budget: "L"   # justified: All runtime consumers must switch together for the suite to compile.
step: "COMMIT"
---

# T4 — Migrate the runtime suite to shared listener instances

## Place in the sequence

- **Blocked by** T3 — Transfer typed listeners and scope diagnostics in Deliver
- **Blocks** T5 — Migrate the TCP client and echo server
- **Wave** 3 · Shared files with T3, T5, T7, T8, T9, T10, T11
- T3–T5 are compile-coupled through `network-generic_managers.ads`. Run the shared gate and commit together after T5.

## Why (user story)

> **As a** Library maintainer
> **I want** examples and tests to exercise the new listener requirements
> **So that** consumers can migrate and detect an incomplete connection handler before execution.
>
> — `spec.md §4, US-05, verbatim` · [Full text](../spec.md)

Migrate the runtime suite to shared listener instances.

## Inlined context

> Separate the five stream events from the two connection events. Keep detailed diagnostics on each concrete transport stream. The owner accepts a source-breaking migration for clients and server factories (brief §7).
>
> — `spec.md §1, Listener split, abridged` · [Full text](../spec.md)

> **Silver proof** · 0 newly unproved runtime checks in changed units · Compare individual findings against revision 2e71885 under identical proof settings, accounting for moved declarations.
> **Diagnostic isolation** · 0 stale or misattributed causes · Compare each flag, kind and code against the expected event in AC-02 through AC-04, including the last direction after socket release.
> **Callback serialization** · At most 1 active callback per Manager · Record peak callback depth across event processing and shutdown with multiple connections.
>
> — `spec.md §6, Quality targets, abridged` · [Full text](../spec.md)

> **A second listener instantiation breaks type identity** · Medium · Share one instance across each protocol and its managers. Build the proof client and both examples. · Library maintainer
>
> — `sad.md §11, Risk mitigation, abridged` · [Full text](../sad.md)

> **Generic_Managers → Generic_Listeners** · Derive the connection role and require Connection_Listener_Access at Connect and Create_Listener.
>
> — `sad.md §5, Boundary, abridged` · [Full text](../sad.md)

> The client implements the five Stream_Listener callbacks. The service delivers them one at a time. Only the two directional closures carry a Boolean Error flag. This example shows two clean closures.
> Immediate failure schedules no callback. Both rejection branches deliver exactly one event without a Stream. For an accepted socket, Server_Listener.Create_Listener transfers a fresh non-null listener. Its first event is Connected with both directions open. Both establishment paths continue with the same dispatch loop.
>
> — `sad.md §6, Event delivery, abridged` · [Full text](../sad.md)

> Choose both views. The private connection implements Network.TCP.Stream. The public package declares these operations.
>
> — `0001-expose-tcp-diagnostics-through-both-stream-views.md §Decision outcome, ADR-0001, abridged` · [Full text](../adr/0001-expose-tcp-diagnostics-through-both-stream-views.md)

> Declare Connected and Rejected as abstract primitives. Connected requires both directions open. Rejected receives Network.Errors.Error and no Stream. Keep Server_Listener and endpoint types in this package.
>
> — `0002-define-connection-listeners-in-generic-managers.md §Decision outcome, ADR-0002, abridged` · [Full text](../adr/0002-define-connection-listeners-in-generic-managers.md)

> After Take_Event, for either directional closure, publish its returned value, dispatch with Error.Is_Error, then clear Current_Error to No_Error before the next event. A clean closure publishes No_Error. Only this dispatch path publishes a failure. A shared failure uses the same original kind and code for both deliveries, clearing the snapshot between them. Stream operations while a callback runs preserve the snapshot even if they queue another event.
>
> — `0003-scope-current-error-to-directional-callbacks.md §Decision outcome, ADR-0003, abridged` · [Full text](../adr/0003-scope-current-error-to-directional-callbacks.md)

> Choose option 2. Network.Generic_Listeners takes `type Context (<>) is limited private;`. Replace the formal type in Network.Generic_Managers with a formal package.
>
> — `0004-pass-the-listener-instance-to-managers.md §Decision outcome, ADR-0004, abridged` · [Full text](../adr/0004-pass-the-listener-instance-to-managers.md)

> Immediate failure leaves the caller's pointer intact. Successful transfer clears it. Preserve the access value when transitioning to Connected. On Rejected or Closed, complete the callback before releasing the slot and freeing the listener exactly once.
>
> — `0005-retain-typed-ownership-in-manager-slots.md §Decision outcome, ADR-0005, abridged` · [Full text](../adr/0005-retain-typed-ownership-in-manager-slots.md)

If a slice is unclear or conflicts with code, read the linked original. Follow the source and avoid guessing.

## Data delta

No DB changes.

> Stream_Listener is a limited interface independent of Network.Errors. Connection_Listener extends it with both abstract setup callbacks. Concrete clients and factory products must implement both. Replace Listener and Listener_Access directly in examples and tests without an adapter (AC-01, AC-09, AC-10).
> Network.TCP.Last_Error (Stream) on the general view and Stream.Last_Error on the TCP class-wide view return Optional_Error by value without an event precondition. Only the queried stream's active failed closure exposes a cause. Repeated reads agree, and a saved copy survives both closures. A shared failure appears independently in both callbacks. Clean closures, unrelated transports, healthy streams and valid queries outside that interval return No_Error.
>
> — `data-model.md §Entities, In-memory state, abridged` · [Full text](../data-model.md)

## API contract

> Use one instance throughout the application. Two instantiations with the same Context declare distinct listener types.
> Replace Manager-instance Listener and Listener_Access with Connection_Listener and Connection_Listener_Access in clients, factories, examples and tests. Update the proof instantiation with Arbitrary_Context. Change both directional Error parameters to Boolean and copy diagnostics inside the callback if needed. Keep Rejected's full Error.
> A concrete connection handler must implement all five inherited events plus Connected and Rejected, even for incoming use only. Omitting either setup primitive fails compilation. A stream-only handler works for a protocol but cannot cross either ownership boundary. Build both examples and run the testsuite without an adapter.
>
> — `public-api.md §Migration, Ada contract, abridged` · [Full text](../contracts/public-api.md)

## Acceptance criteria

### AC-10

> **Given** the replacement of Listener and Listener_Access by Connection_Listener and Connection_Listener_Access
> **When** the Library maintainer builds the migrated examples and runs the tests
> **Then** the examples build and the tests pass without a compatibility adapter.
>
> — `spec.md §5, AC-10, verbatim` · [Full text](../spec.md)

## Checklist

- [x] Locate the relevant declarations and scenarios in `testsuite/src/example_clients.ads`, `testsuite/src/example_clients.adb`, `testsuite/src/server_scenarios.adb`, `testsuite/src/test_managers.adb`, `testsuite/src/test_closes.adb`, `testsuite/src/test_failures.adb`, `testsuite/src/test_stress.adb`.
- [x] Update each test context, extension aggregate, factory and access value. Retain existing cause assertions by copying Last_Error during closure. Preserve full Rejected payload checks.
- [x] Check the edge case below and capture the result for review.

## Edge cases

| Case | Behaviour |
|---|---|
| Clean end | Check False and No_Error before accessing any Value. |

## Definition of Done

- [x] The migrated testsuite passes including end-to-end and stress scenarios.
- [x] Verify the quoted constraints and check touched Ada units for style and compiler warnings.
- [x] Run `alr build` and `alr -C testsuite/ run`. Build both example crates in the shared gate.
