---
id: "T5"
title: "Migrate the TCP client and echo server"
layer: "wiring"
deps: ["T4"]
acs: ["AC-07", "AC-10"]
dod: "Both alr -C examples/tcp_client build and alr -C examples/tcp_echo_server build pass without adapters."
files_hint: ["source/network-generic_managers.ads", "examples/tcp_client/src/", "examples/tcp_echo_server/src/"]
status: "done"
blocks: ["T6", "T7", "T8", "T9", "T10", "T12"]
owner: "TBD lead"
estimate: "4h"
context_budget: "M"
step: "COMMIT"
---

# T5 — Migrate the TCP client and echo server

## Place in the sequence

- **Blocked by** T4 — Migrate the runtime suite to shared listener instances
- **Blocks** T6 — Check both ownership boundaries at compile time, T7 — Exercise independent failures through descriptor release, T8 — Verify shared causes and isolation across streams and reuse, T9 — Trace outgoing transfer, rejection and pending shutdown, T10 — Trace fresh factory products and serialized callbacks, T12 — Document and compile the migration examples
- **Wave** 4 · Shared files with T3, T4
- T3–T5 are compile-coupled through `network-generic_managers.ads`. Run the shared gate and commit together after T5.

## Why (user story)

> **As a** Library maintainer
> **I want** examples and tests to exercise the new listener requirements
> **So that** consumers can migrate and detect an incomplete connection handler before execution.
>
> — `spec.md §4, US-05, verbatim` · [Full text](../spec.md)

Migrate the TCP client and echo server.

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

> Immediate failure schedules no callback. Both rejection branches deliver exactly one event without a Stream. For an accepted socket, Server_Listener.Create_Listener transfers a fresh non-null listener. Its first event is Connected with both directions open. Both establishment paths continue with the same dispatch loop.
> S->>C: Deliver Connected first with both directions open
>
> — `sad.md §6, Event delivery, abridged` · [Full text](../sad.md)

> Choose both views. The private connection implements Network.TCP.Stream. The public package declares these operations.
>
> — `0001-expose-tcp-diagnostics-through-both-stream-views.md §Decision outcome, ADR-0001, abridged` · [Full text](../adr/0001-expose-tcp-diagnostics-through-both-stream-views.md)

> Declare Connected and Rejected as abstract primitives. Connected requires both directions open. Rejected receives Network.Errors.Error and no Stream. Keep Server_Listener and endpoint types in this package.
>
> — `0002-define-connection-listeners-in-generic-managers.md §Decision outcome, ADR-0002, abridged` · [Full text](../adr/0002-define-connection-listeners-in-generic-managers.md)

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
> * **Incoming (AC-07).** Each successful acceptance transfers a fresh non-null listener from Create_Listener into its own connection slot. Connected runs first. The listening slot retains the factory.
>
> — `data-model.md §Entities, In-memory state, abridged` · [Full text](../data-model.md)

## API contract

> Use one instance throughout the application. Two instantiations with the same Context declare distinct listener types.
> Replace Manager-instance Listener and Listener_Access with Connection_Listener and Connection_Listener_Access in clients, factories, examples and tests. Update the proof instantiation with Arbitrary_Context. Change both directional Error parameters to Boolean and copy diagnostics inside the callback if needed. Keep Rejected's full Error.
> A concrete connection handler must implement all five inherited events plus Connected and Rejected, even for incoming use only. Omitting either setup primitive fails compilation. A stream-only handler works for a protocol but cannot cross either ownership boundary. Build both examples and run the testsuite without an adapter.
>
> — `public-api.md §Migration, Ada contract, abridged` · [Full text](../contracts/public-api.md)

## Acceptance criteria

### AC-07

> **Given** a server accepts a connection
> **When** its factory transfers a fresh Connection_Listener to the Manager
> **Then** Connected is the first event for that listener, with both directions open.
>
> — `spec.md §5, AC-07, verbatim` · [Full text](../spec.md)

### AC-10

> **Given** the replacement of Listener and Listener_Access by Connection_Listener and Connection_Listener_Access
> **When** the Library maintainer builds the migrated examples and runs the tests
> **Then** the examples build and the tests pass without a compatibility adapter.
>
> — `spec.md §5, AC-10, verbatim` · [Full text](../spec.md)

## Checklist

- [x] Locate the relevant declarations and scenarios in `examples/tcp_client/src/`, `examples/tcp_echo_server/src/`.
- [x] Update Simple_Clients and both mains. Share the instance per application and return a fresh typed handler from the echo factory. Copy any needed TCP details before returning.
- [x] Check the edge case below and capture the result for review.

## Edge cases

| Case | Behaviour |
|---|---|
| Incoming-only handler | Supply both setup overrides even when rejection is unreachable. |

## Definition of Done

- [x] Both alr -C examples/tcp_client build and alr -C examples/tcp_echo_server build pass without adapters.
- [x] Verify the quoted constraints and check touched Ada units for style and compiler warnings.
- [x] Run `alr build` and `alr -C testsuite/ run`. Build both example crates in the shared gate.
