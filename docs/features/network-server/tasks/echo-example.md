---
id: "T11"
title: "Build the standalone SPARK echo server"
layer: "app"
deps: ["T9"]
acs: ["AC-08", "AC-17"]
dod: "The tcp_echo_server loopback smoke test returns the exact request through half-close and the example passes Silver."
files_hint: ["examples/tcp_echo_server/"]
file: "docs/features/network-server/tasks/echo-example.md"
status: "done"
blocks: ["T14"]
owner: "TBD lead"
estimate: "7h"
context_budget: "M"
step: "COMMIT"
---

# T11 — Build the standalone SPARK echo server

## Place in the sequence

- **Blocked by** T9 — Dispatch admission and failures through the matching server
- **Blocks** T14 — Record Silver, regression and security evidence
- **Wave 9** — after prerequisites. Independent files.

## Why (user story)

> **As a** Library maintainer
> **I want** to verify the library and echo server example at Silver and run the existing client scenarios
> **So that** I can check both proof coverage and client behavior before release.
>
> — [`spec.md §4, US-06, verbatim`](../spec.md)

Create alire.toml, tcp_echo_server.gpr and src/tcp_echo_server.adb following the client project and pin network to ../...

## Inlined context

> The client milestone is complete. The next experiment is to demonstrate a
> working echo server while retaining the same proof standard. There is no external
> deadline or downstream compatibility commitment.
>
> One Manager handles both directions. The application supplies a fresh Listener
> for each admitted connection. That Listener receives the same events and Stream
> as an outgoing connection and follows the same close rules.
>
> — [`spec.md §1, approach, abridged`](../spec.md)

> | N1 Silver proof | Zero unproved checks, flow errors or flow warnings in the library and echo server example. No suppressed warnings or proof justifications. | Inspect proof reports for all non-generic units, dedicated proof instantiations of generic units and the example. Review sources and proof settings for suppressions. |
> - **Data classification:** confidential — payloads may contain sensitive application data. The library does not persist or log payloads or peer addresses.
>
> — [`spec.md §6, quality constraints, abridged`](../spec.md)

> | R5 | Factory allocation may raise Storage_Error outside the allocation model of GNATprove. | Medium | Document the assumption of sufficient storage and provision the factory for the configured capacity. | Application developer |
>
> — [`sad.md §11, risk controls, abridged`](../sad.md)

> examples/tcp_echo_server/      Host application and proof target
>
> — [`sad.md §5, responsibilities, abridged`](../sad.md)

>             S->>C: Deliver Can_Read or Can_Write for an open direction
>             C->>S: Send known nonempty bytes, echo received bytes in order or drain replies while sending
>             S-->>C: Report the actual byte count
>             C-->>S: Retain unsent bytes and return from the callback
>         else An endpoint finishes sending during a callback
>             S->>C: Dispatch the callback that completes sending
>             C->>S: Close output after the last request byte or after input ends and all echoes are sent
>             S-->>C: Return immediately with input unaffected
>             C-->>S: Finish the callback
>             S->>C: Deliver Output_Closed once
>             C-->>S: Return from Output_Closed
>         else The peer ends output and all input has been read
>             S->>C: Deliver Input_Closed once without error
>             C-->>S: Return without discarding pending output
> **Static verification (AC-17).** Silver proof runs outside the execution of the scenarios. Check the library and echo server proof reports separately. Both must show zero unproved runtime checks.
>
> — [`sad.md §6, runtime, abridged`](../sad.md)

> Follow the tcp_client manifest and project file. Give the echo server its own Alire crate, `alire.toml` and `tcp_echo_server.gpr`. Pin the network dependency to `../..`. Use `src/tcp_echo_server.adb` as the main unit, Alire-generated configuration in `config/`, profile-specific objects under `.obj/` and the executable in `bin/`.
> Match the client's Ada 2022 build switches and GNATprove settings (`-j0`, `--level=1`, `--checks-as-errors=on`, `--warnings=error`). Verify the library, concrete proof instantiation and echo server, and run the regression testsuite. Measure the example proof time separately from the library proof (N6).
>
> — [`sad.md §7, build and verification, abridged`](../sad.md)

> After finding capacity, the Manager passes the accepted descriptor and free slot index to Network.Connections.Adopt with the shared poll set. Adopt takes responsibility for the descriptor on entry. If registration fails, Adopt closes it once and leaves the Connection closed. The Manager reports the original error through Accept_Failed without calling the factory or closing the descriptor again.
>
> — [`adr/0003-adopt-accepted-sockets-before-calling-the-factory.md §Decision outcome, ADR-0003, abridged`](../adr/0003-adopt-accepted-sockets-before-calling-the-factory.md)

If a slice is incomplete or conflicts with code, open the linked source and follow it. Do not guess.

## Data delta

No DB changes.

> | Factory result | Listener_Access | Fresh and non-null for each admission. Install with the adopted Connection. Null violates the factory contract (spec §1). |
>
> — [`data-model.md §Entities, in-memory constraints, abridged`](../data-model.md)

## API contract

> | Registered successfully | Call Create_Listener exactly once with the peer's octets in written order, port and Context. |
>
> — [`contracts/public-api.md §Drive admission and callbacks, Ada contract, abridged`](../contracts/public-api.md)

> All failure paths skip the factory and keep listening. For example, after an overload notification, releasing a connection allows a later peer such as `127.0.0.1:49152` to reach Create_Listener with `[127, 0, 0, 1]` and `49152`. The application must provision enough storage and transfer a fresh non-null Listener. Returning null violates the postcondition. The library never logs or persists peer addresses or payloads.
>
> — [`contracts/public-api.md §Drive admission and callbacks, Ada contract, abridged`](../contracts/public-api.md)

> For example, send `abc` on Can_Write, retaining any unsent suffix. Close output after the last byte. Output_Closed follows the callback once and input remains usable. On Can_Read, consume the bytes actually returned. A clean peer half-close delivers Input_Closed once without error after draining input. The server finishes writing its echo before closing output. The client receives exactly `abc`. With both directions closed, Closed runs once and the Manager frees the Listener before reusing its slot.
>
> — [`contracts/public-api.md §Exchange bytes and shut down, Ada contract, abridged`](../contracts/public-api.md)

## Acceptance criteria

### AC-08 (US-02) — cross-context

> **Given** an established incoming connection
> **When** the application exchanges data and closes either direction
> **Then** the Listener observes the same readiness, byte transfer, half-close and terminal event rules as for an established outgoing connection.
>
> — [`spec.md §5, AC-08, verbatim`](../spec.md)

### AC-17 (US-06) — happy

> **Given** the extended library and echo server example
> **When** the Library maintainer checks both at Silver
> **Then** both proof reports show zero unproved runtime checks.
>
> — [`spec.md §5, AC-17, verbatim`](../spec.md)

## Checklist

- [x] Create alire.toml, tcp_echo_server.gpr and src/tcp_echo_server.adb following the client project and pin network to ../.. — `examples/tcp_echo_server/`.
- [x] Initialize, Listen and drive events with a fresh bounded echo handler per peer, handle failures and document storage assumptions — `examples/tcp_echo_server/`.

## Edge cases

| Case | Behaviour |
|---|---|
| Short write | Retain the unsent suffix through input closure and close output only after flushing |

## Definition of Done

- [x] The tcp_echo_server loopback smoke test returns the exact request through half-close and the example passes Silver.
- [x] Check the constraints above and run `alr build` and `alr -C testsuite/ run` without regressions.
