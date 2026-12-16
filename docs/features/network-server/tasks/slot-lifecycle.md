---
id: "T6"
title: "Represent slot ownership and release each variant at shutdown"
layer: "domain"
deps: ["T5"]
acs: ["AC-12", "AC-14", "AC-16"]
dod: "Test_Managers covers rejection, establishment, shutdown and reuse and the concrete Manager proof passes before Listen creates live server slots."
files_hint: ["source/network-generic_managers.ads", "source/network-generic_managers.adb", "source/network-proof_instantiation.ads", "testsuite/src/test_managers.adb"]
file: "docs/features/network-server/tasks/slot-lifecycle.md"
status: "done"
blocks: ["T7"]
owner: "TBD lead"
estimate: "7h"
context_budget: "M"
step: "COMMIT"
---

# T6 — Represent slot ownership and release each variant at shutdown

## Place in the sequence

- **Blocked by** T5 — Implement private listening socket ownership
- **Blocks** T7 — Register servers and transfer ownership only on success
- **Wave 5** — after prerequisites. Serialize shared files with T7, T8, T9.

## Why (user story)

> **As a** Application developer
> **I want** to release listening sockets, connections and their application objects in one shutdown
> **So that** I can safely reuse the Manager.
>
> — [`spec.md §4, US-05, verbatim`](../spec.md)

Introduce the server primitives with a concrete test implementation and initialize all slots as Available.

## Inlined context

> One Manager handles both directions. The application supplies a fresh Listener
> for each admitted connection. That Listener receives the same events and Stream
> as an outgoing connection and follows the same close rules.
>
> Each listening socket occupies one slot in the Manager's shared capacity.
>
> — [`spec.md §1, approach, abridged`](../spec.md)

> | N1 Silver proof | Zero unproved checks, flow errors or flow warnings in the library and echo server example. No suppressed warnings or proof justifications. | Inspect proof reports for all non-generic units, dedicated proof instantiations of generic units and the example. Review sources and proof settings for suppressions. |
>
> — [`spec.md §6, quality constraints, abridged`](../spec.md)

> | R1 | The real Connection and Manager invariants may complicate changes of slot discriminant. | Medium | Initialize all slots explicitly as Available. Repeat the isolated proof with the real types. GNATprove FSF 16.2.0 discharged 24/24 checks in the model. | Library maintainer |
> | R2 | Slot kind and transport state may diverge during establishment or terminal delivery. | High | Specify and prove the allowed transitions, including Released while a terminal callback is pending. | Library maintainer |
>
> — [`sad.md §11, risk controls, abridged`](../sad.md)

> ├── Network.Generic_Managers   Listen, Server_Listener, slot ownership and dispatch
> └── Network.Proof_Instantiation  Concrete Manager instance for proof
>
> — [`sad.md §5, responsibilities, abridged`](../sad.md)

> Shutdown performs no waits or accepts. It visits slots once in index order. Each completed iteration leaves all visited slots Available. A Server_Listener may be released before or after the Listeners it created. Application callbacks must be independent of that ordering. After the pass the Manager closes the poll set and can be initialized again (AC-12, AC-14).
>             Lib->>OS: Remove registration and close listening socket
>             Lib->>Lib: Free Server_Listener
>         else Connecting or Connected
>             Lib->>Lib: Finish connection and release remaining socket resources
>             Lib->>Host: Deliver required end events and Rejected or Closed in order
>             Host-->>Lib: Return from final callback
>             Lib->>Lib: Free Listener
>
> — [`sad.md §6, runtime, abridged`](../sad.md)

> Available has no resources. Listening owns a listening socket and a Server_Listener. Connecting and Connected share a Connection and Listener. The separate kinds distinguish pending outgoing attempts from established connections while keeping the same ownership layout.
>
> — [`adr/0001-use-four-discriminated-slot-states.md §Decision outcome, ADR-0001, abridged`](../adr/0001-use-four-discriminated-slot-states.md)

If a slice is incomplete or conflicts with code, open the linked source and follow it. Do not guess.

## Data delta

No DB changes.

> | Available | None | A successful operation installs a complete variant. |
> | Listening | One listening socket and one non-null Server_Listener | Successful Listen clears the caller's owning reference. Accept failures leave both resources in place. |
> | Connecting | One outgoing Connection and one non-null Listener | Establishment preserves the pair and changes Kind before the Connected callback. Rejection retains ownership through Rejected. |
> | Connected | One established Connection and one non-null Listener | Incoming connections enter directly. Connected runs first with both Stream directions open. Ownership continues through Closed. |
> Connection_State tracks transport independently. Released means the descriptor has closed and terminal delivery is due. Keep the slot occupied through terminal delivery even as transport reaches Closed. Free the Listener once before reuse. Shutdown visits each slot once, closes held sockets, frees each owned callback object once and leaves the Manager ready for reinitialization (AC-12–14).
>
> — [`data-model.md §Entities, in-memory constraints, abridged`](../data-model.md)

## API contract

> ```ada
>    type Octet is range 0 .. 255;
>
>    type IPv4_Octets is array (1 .. 4) of Octet;
>
>    type Port_Number is range 1 .. 65_535;
>
>    type Server_Listener is limited interface;
>
>    type Server_Listener_Access is access Server_Listener'Class;
>
>    procedure Create_Listener
>      (Self           : in out Server_Listener;
>       Remote_Address : IPv4_Octets;
>       Remote_Port    : Port_Number;
>       Context        : in out Generic_Managers.Context;
>       Listener       : out Listener_Access)
>    is abstract
>    with Global => null, Post'Class => Listener /= null;
>
>    procedure Accept_Failed
>      (Self    : in out Server_Listener;
>       Error   : Network.Errors.Error;
>       Context : in out Generic_Managers.Context)
>    is abstract
>    with Global => null;
> ```
>
> — [`contracts/public-api.md §Register a server, Ada contract, abridged`](../contracts/public-api.md)

> Call `Shutdown (Manager_Instance, State)` on an open Manager. In one pass, skip available slots, close listening sockets and free their Server_Listeners, and finish pending or established connections with required end events and terminal Rejected or Closed before freeing each Listener. Close the poll set last. Each owned object is released exactly once. Is_Open and Holds_Listeners are then false and Initialize can run again.
>
> — [`contracts/public-api.md §Exchange bytes and shut down, Ada contract, abridged`](../contracts/public-api.md)

## Acceptance criteria

### AC-12 (US-04) — domain invariant

> **Given** several events are pending across listening sockets and connections
> **When** the Manager dispatches callbacks during event processing or shutdown
> **Then** each callback returns before the next begins, including factory and failure callbacks.
>
> — [`spec.md §5, AC-12, verbatim`](../spec.md)

### AC-14 (US-05) — domain invariant

> **Given** a Manager owns listening sockets and established connections
> **When** the application calls Shutdown
> **Then** all sockets close, all owned Listener and Server_Listener objects are released exactly once and the closed Manager can be initialized again.
>
> — [`spec.md §5, AC-14, verbatim`](../spec.md)

### AC-16 (US-06) — cross-context

> **Given** the library includes server support
> **When** the Library maintainer runs all existing client scenarios
> **Then** every scenario passes with its original behavioral expectations.
>
> — [`spec.md §5, AC-16, verbatim`](../spec.md)

## Checklist

- [x] Introduce the server primitives with a concrete test implementation and initialize all slots as Available — `source/network-generic_managers.adb`.
- [x] Migrate outgoing transitions, queries, cleanup and one-pass Shutdown together and prove the visited prefix invariant — `source/network-generic_managers.ads`, `source/network-generic_managers.adb`, `source/network-proof_instantiation.ads`, `testsuite/src/test_managers.adb`.

## Edge cases

| Case | Behaviour |
|---|---|
| Transport Released | Retain the occupied variant until terminal delivery returns |

## Definition of Done

- [x] Test_Managers covers rejection, establishment, shutdown and reuse and the concrete Manager proof passes before Listen creates live server slots.
- [x] Check the constraints above and run `alr build` and `alr -C testsuite/ run` without regressions.
