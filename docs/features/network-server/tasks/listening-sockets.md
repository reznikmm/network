---
id: "T5"
title: "Implement private listening socket ownership"
layer: "infra"
deps: ["T4"]
acs: ["AC-01", "AC-03", "AC-04", "AC-10"]
dod: "Network.Linux_Tests checks setup rollback, successful accept, would-block and close against descriptor baselines."
files_hint: ["source/network-listening_sockets.ads", "source/network-listening_sockets.adb", "testsuite/src/network-linux_tests.adb"]
file: "docs/features/network-server/tasks/listening-sockets.md"
status: "done"
blocks: ["T6"]
owner: "TBD lead"
estimate: "6h"
context_budget: "M"
step: "COMMIT"
---

# T5 — Implement private listening socket ownership

## Place in the sequence

- **Blocked by** T4 — Register level-triggered input for listening sockets
- **Blocks** T6 — Represent slot ownership and release each variant at shutdown
- **Wave 4** — after prerequisites. Serialize shared files with T1, T3.

## Why (user story)

> **As a** Application developer
> **I want** to start listening on a numeric IPv4 address and port and receive the result immediately
> **So that** I can correct a failed start before processing events.
>
> — [`spec.md §4, US-01, verbatim`](../spec.md)

Open, bind, listen and register with rollback at each acquisition and explicit removal on close.

## Inlined context

> If the requested address and port are already in use, the listen operation
> returns the new Error kind `Address_In_Use` with the operating system error code.
> This extends the closed set in the client specification (AC-09).
>
> — [`spec.md §1, approach, abridged`](../spec.md)

> | N2 Trusted boundary | Document 100% of Trusted contracts. Only operating system call bindings may be excluded from SPARK analysis. | Compare the trusted contract list with the bindings and all analysis exclusions. Verify that Manager and polling logic remain in scope. |
>
> — [`spec.md §6, quality constraints, abridged`](../spec.md)

> | R3 | Admission failure may leak or double-close a descriptor. | High | Test each handoff and registration failure, check descriptor counts and verify the cleanup contracts. | Library maintainer |
>
> — [`sad.md §11, risk controls, abridged`](../sad.md)

> ├── Network.Listening_Sockets  Open, bind, listen, register, accept and close
> Network.Listening_Sockets returns an accepted descriptor and remote endpoint to the Manager. The Manager either closes the excess descriptor or transfers it to Adopt. The transport packages do not invoke application callbacks.
>
> — [`sad.md §5, responsibilities, abridged`](../sad.md)

> The listening registration survives every branch. Each successful accept yields a separate descriptor. The Manager closes it on overload and Adopt closes it on registration failure. A would-block result produces no failure callback (AC-09, AC-10, N7).
>             S->>X: Open, bind, listen and register, stopping at the first error
>             else Bind reports an exclusively occupied endpoint
>                 X-->>S: Report the operating system error
>                 S->>X: Close the new socket
>                 S-->>C: Return Address_In_Use with the original code
>             else Other setup failure
>                 X-->>S: Report the setup error
>                 S->>X: Release any resources acquired by this attempt
>                 S-->>C: Return the setup error
>
> — [`sad.md §6, runtime, abridged`](../sad.md)

> Register listening sockets with EPOLLIN and omit EPOLLET. Preserve the existing edge mask for data connections. A ready listening socket gets one non-blocking accept attempt per wait. A would-block result means no connection is available. Report actual failures through Accept_Failed and keep the registration active. If capacity is exhausted after a successful accept, close the new descriptor before reporting Resources_Exhausted and skip the factory.
>
> — [`adr/0002-use-level-triggered-listening-sockets.md §Decision outcome, ADR-0002, abridged`](../adr/0002-use-level-triggered-listening-sockets.md)

> Network.Listening_Sockets handles socket creation, binding, listening, poll registration, non-blocking acceptance and closure. It cleans up partial setup on failure. Its contracts describe the lifetime of the listening descriptor independently of the application Context and callback types.
>
> — [`adr/0004-isolate-listening-sockets-in-a-private-package.md §Decision outcome, ADR-0004, abridged`](../adr/0004-isolate-listening-sockets-in-a-private-package.md)

If a slice is incomplete or conflicts with code, open the linked source and follow it. Do not guess.

## Data delta

No DB changes.

> The private listening socket uses level-triggered input. Attempt one non-blocking accept per ready listening socket per wait. Would-block ends the attempt silently. Report actual accept errors. At capacity, close the excess descriptor before reporting Resources_Exhausted. Otherwise Adopt registers the descriptor for edge-triggered connection events and closes it on registration failure before notification. None of these failure paths calls the factory (ADRs 0002–0004, SAD §§6.1–6.2).
>
> — [`data-model.md §Entities, in-memory constraints, abridged`](../data-model.md)

## API contract

Internal — no API surface.

## Acceptance criteria

### AC-01 (US-01) — happy

> **Given** an open Manager with free capacity and an available numeric IPv4 address and port
> **When** the Application developer calls Listen with a Server_Listener
> **Then** Listen succeeds without waiting for a client, the Manager owns the Server_Listener and the caller’s owning reference is cleared.
>
> — [`spec.md §5, AC-01, verbatim`](../spec.md)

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

### AC-10 (US-03) — error

> **Given** an active listening socket
> **When** the operating system reports an actual acceptance failure
> **Then** the corresponding Server_Listener receives Accept_Failed with the Error and its operating system code, and listening remains active.
>
> — [`spec.md §5, AC-10, verbatim`](../spec.md)

## Checklist

- [x] Open, bind, listen and register with rollback at each acquisition and explicit removal on close — `source/network-listening_sockets.adb`.
- [x] Return one accepted descriptor and endpoint or distinguish empty queue from failure without invoking callbacks — `source/network-listening_sockets.ads`, `source/network-listening_sockets.adb`, `testsuite/src/network-linux_tests.adb`.

## Edge cases

| Case | Behaviour |
|---|---|
| Partial setup | Release only acquired resources and preserve the first error |

## Definition of Done

- [x] Network.Linux_Tests checks setup rollback, successful accept, would-block and close against descriptor baselines.
- [x] Check the constraints above and run `alr build` and `alr -C testsuite/ run` without regressions.
