---
id: "T7"
title: "Register servers and transfer ownership only on success"
layer: "ports"
deps: ["T6"]
acs: ["AC-01", "AC-02", "AC-03", "AC-04", "AC-05", "AC-13"]
dod: "Test_Managers checks both live registrations, every setup outcome, null on success, unchanged owner on failure and exactly one release per server."
files_hint: ["source/network-generic_managers.ads", "source/network-generic_managers.adb", "testsuite/src/test_managers.adb"]
file: "docs/features/network-server/tasks/listen.md"
status: "done"
blocks: ["T8"]
owner: "TBD lead"
estimate: "6h"
context_budget: "M"
step: "COMMIT"
---

# T7 — Register servers and transfer ownership only on success

## Place in the sequence

- **Blocked by** T6 — Represent slot ownership and release each variant at shutdown
- **Blocks** T8 — Drain existing events before slot reuse
- **Wave 6** — after prerequisites. Serialize shared files with T6, T8, T9.

## Why (user story)

> **As a** Application developer
> **I want** to start listening on a numeric IPv4 address and port and receive the result immediately
> **So that** I can correct a failed start before processing events.
>
> — [`spec.md §4, US-01, verbatim`](../spec.md)

Implement Listen with Parse before capacity lookup and commit the Listening variant only after registration.

## Inlined context

> Each listening socket occupies one slot in the Manager's shared capacity.
> When all slots are occupied, the Manager accepts the incoming connection and
> immediately closes it without calling the factory. When capacity is available,
> the factory must return a fresh, non-null Listener. Returning null violates
> the factory contract.
>
> — [`spec.md §1, approach, abridged`](../spec.md)

> | N1 Silver proof | Zero unproved checks, flow errors or flow warnings in the library and echo server example. No suppressed warnings or proof justifications. | Inspect proof reports for all non-generic units, dedicated proof instantiations of generic units and the example. Review sources and proof settings for suppressions. |
>   - Malformed listening addresses are rejected before any operating system call to establish a listening socket (AC-02).
>
> — [`spec.md §6, quality constraints, abridged`](../spec.md)

> | R7 | Another process may claim the test port before Listen. | Low | Follow the testsuite's Unused_Port convention and report binding failures explicitly. | Library maintainer |
>
> — [`sad.md §11, risk controls, abridged`](../sad.md)

> ├── Network.Generic_Managers   Listen, Server_Listener, slot ownership and dispatch
> ├── Network.Addresses          Numeric IPv4 endpoint validation
> ├── Network.Errors             Error kinds including Address_In_Use
> ├── Network.Listening_Sockets  Open, bind, listen, register, accept and close
>
> — [`sad.md §5, responsibilities, abridged`](../sad.md)

> A successful Listen transfers ownership only after registration. On failure the caller retains the Server_Listener, the attempt leaves no socket or slot allocated and no callback runs. The following sequence shows a successful exchange with both endpoints under one Manager (AC-01, AC-06–08, AC-11, AC-15).
>             S->>X: Open, bind, listen and register, stopping at the first error
>
> — [`sad.md §6, runtime, abridged`](../sad.md)

> Available has no resources. Listening owns a listening socket and a Server_Listener. Connecting and Connected share a Connection and Listener. The separate kinds distinguish pending outgoing attempts from established connections while keeping the same ownership layout.
>
> — [`adr/0001-use-four-discriminated-slot-states.md §Decision outcome, ADR-0001, abridged`](../adr/0001-use-four-discriminated-slot-states.md)

> Network.Listening_Sockets handles socket creation, binding, listening, poll registration, non-blocking acceptance and closure. It cleans up partial setup on failure. Its contracts describe the lifetime of the listening descriptor independently of the application Context and callback types.
>
> — [`adr/0004-isolate-listening-sockets-in-a-private-package.md §Decision outcome, ADR-0004, abridged`](../adr/0004-isolate-listening-sockets-in-a-private-package.md)

> Extend Network.Errors.Error_Kind and its English Description. Map EADDRINUSE to Address_In_Use centrally and retain the original code. Keep all other mappings unchanged.
>
> — [`adr/0006-map-address-in-use-in-the-shared-error-converter.md §Decision outcome, ADR-0006, abridged`](../adr/0006-map-address-in-use-in-the-shared-error-converter.md)

If a slice is incomplete or conflicts with code, open the linked source and follow it. Do not guess.

## Data delta

No DB changes.

> | Listening | One listening socket and one non-null Server_Listener | Successful Listen clears the caller's owning reference. Accept failures leave both resources in place. |
> | Local endpoint | Address after parsing | Host is four octets in 0 .. 255. Port is a Port_Number in 1 .. 65_535. Apply the client numeric IPv4 grammar before checking capacity (AC-02, SAD §6.4). |
> | Listen outcome | Optional_Error | Value exists only when Is_Error is true. Any failure preserves caller ownership, leaves no new slot or socket and invokes no callback (AC-01–05). |
>
> — [`data-model.md §Entities, in-memory constraints, abridged`](../data-model.md)

## API contract

> ```ada
>    procedure Listen
>      (Self     : in out Open_Manager;
>       Address  : String;
>       Server   : in out Server_Listener_Access;
>       Error    : out Network.Errors.Optional_Error)
>    with
>      Global => null,
>      Pre    => Server /= null and not Error'Constrained,
>      Post   =>
>        (if Error.Is_Error then Server /= null else Server = null)
>        and (if Error.Is_Error
>               and then Error.Value.Kind = Network.Errors.Invalid_Address
>             then Error.Value.Code = 0);
> ```
>
> — [`contracts/public-api.md §Register a server, Ada contract, abridged`](../contracts/public-api.md)

> | Invalid endpoint, including `127.0.0.1:0`, even at capacity | Invalid_Address | 0 |
> | Valid endpoint and no free slot | Resources_Exhausted | 0 |
> | Exclusive bind conflict | Address_In_Use | Original EADDRINUSE code |
> | Other setup failure | Shared converter result | Original system code for kernel failures |
>
> — [`contracts/public-api.md §Register a server, Ada contract, abridged`](../contracts/public-api.md)

> Parse requires four dotted decimal octets in 0 .. 255 followed by a colon and a decimal port in 1 .. 65_535. Reject leading zeros and whitespace before any socket operation.
>
> — [`contracts/public-api.md §Register a server, Ada contract, abridged`](../contracts/public-api.md)

## Acceptance criteria

### AC-01 (US-01) — happy

> **Given** an open Manager with free capacity and an available numeric IPv4 address and port
> **When** the Application developer calls Listen with a Server_Listener
> **Then** Listen succeeds without waiting for a client, the Manager owns the Server_Listener and the caller’s owning reference is cleared.
>
> — [`spec.md §5, AC-01, verbatim`](../spec.md)

### AC-02 (US-01) — error

> **Given** an address outside the numeric IPv4 and port grammar of client criterion AC-02, including port zero
> **When** the Application developer calls Listen
> **Then** Listen immediately returns Invalid_Address with operating system code zero.
>
> — [`spec.md §5, AC-02, verbatim`](../spec.md)

### AC-03 (US-01) — error

> **Given** another socket holds the requested address and port exclusively
> **When** the Application developer calls Listen there
> **Then** Listen returns Address_In_Use with the operating system error code.
>
> — [`spec.md §5, AC-03, verbatim`](../spec.md)

### AC-04 (US-01) — domain invariant

> **Given** the caller owns a Server_Listener
> **When** Listen fails for any reason, including a full Manager
> **Then** the caller retains ownership, no callback runs for that attempt and the attempt leaves no slot or socket allocated.
>
> — [`spec.md §5, AC-04, verbatim`](../spec.md)

### AC-05 (US-04) — domain invariant

> **Given** an open Manager with two free slots and two available endpoints
> **When** the application starts listening on both with separate Server_Listener objects
> **Then** both remain active, each consumes one slot and a further Listen on an available endpoint returns Resources_Exhausted.
>
> — [`spec.md §5, AC-05, verbatim`](../spec.md)

### AC-13 (US-01) — authorization

> **Given** Listen has transferred ownership of a Server_Listener to the Manager
> **When** the caller tries to access that object through its previous owning reference
> **Then** the cleared reference grants no access to the object while the Manager owns it.
>
> — [`spec.md §5, AC-13, verbatim`](../spec.md)

## Checklist

- [x] Implement Listen with Parse before capacity lookup and commit the Listening variant only after registration — `source/network-generic_managers.adb`.
- [x] Exercise two endpoints, caller references, Holds_Listeners, rollback, shutdown and reinitialization — `source/network-generic_managers.ads`, `source/network-generic_managers.adb`, `testsuite/src/test_managers.adb`.

## Edge cases

| Case | Behaviour |
|---|---|
| Malformed at capacity | Return Invalid_Address with code zero and preserve the caller reference |

## Definition of Done

- [x] Test_Managers checks both live registrations, every setup outcome, null on success, unchanged owner on failure and exactly one release per server.
- [x] Check the constraints above and run `alr build` and `alr -C testsuite/ run` without regressions.
