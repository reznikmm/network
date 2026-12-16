---
id: "T3"
title: "Bind Linux listening and nonblocking accept operations"
layer: "infra"
deps: ["T1"]
acs: ["AC-03", "AC-06", "AC-10"]
dod: "Network.Linux_Tests checks bind conflict, empty queue, real failure and a loopback peer endpoint."
files_hint: ["source/network-linux.ads", "source/network-linux.adb", "testsuite/src/network-linux_tests.adb"]
file: "docs/features/network-server/tasks/bindings.md"
status: "done"
blocks: ["T4"]
owner: "TBD lead"
estimate: "5h"
context_budget: "M"
step: "COMMIT"
---

# T3 — Bind Linux listening and nonblocking accept operations

## Place in the sequence

- **Blocked by** T1 — Map EADDRINUSE in the shared converter
- **Blocks** T4 — Register level-triggered input for listening sockets
- **Wave 2** — after prerequisites. Serialize shared files with T1, T4, T5.

## Why (user story)

> **As a** Application developer
> **I want** to receive notifications of operating system failures and exhausted capacity
> **So that** I can diagnose why connections are being lost while the server keeps listening.
>
> — [`spec.md §4, US-03, verbatim`](../spec.md)

Add bind, listen and nonblocking accept bindings with documented Trusted contracts.

## Inlined context

> Once listening starts, the Manager reports failures to the Server_Listener
> through `Accept_Failed`, passing an Error and keeping the listening socket
> active. The same callback reports slot exhaustion after the Manager closes
>
> — [`spec.md §1, approach, abridged`](../spec.md)

> | N2 Trusted boundary | Document 100% of Trusted contracts. Only operating system call bindings may be excluded from SPARK analysis. | Compare the trusted contract list with the bindings and all analysis exclusions. Verify that Manager and polling logic remain in scope. |
> - **Data classification:** confidential — payloads may contain sensitive application data. The library does not persist or log payloads or peer addresses.
>
> — [`spec.md §6, quality constraints, abridged`](../spec.md)

> | R3 | Admission failure may leak or double-close a descriptor. | High | Test each handoff and registration failure, check descriptor counts and verify the cleanup contracts. | Library maintainer |
>
> — [`sad.md §11, risk controls, abridged`](../sad.md)

> ├── Network.Linux              System call bindings and error translation
>
> — [`sad.md §5, responsibilities, abridged`](../sad.md)

>     Lib->>OS: Attempt non-blocking accept
>     alt Queue empty
>         OS-->>Lib: Would block
>     else Actual acceptance failure
>         OS-->>Lib: Return operating system error
>         Lib->>Host: Accept_Failed with original error code
>             S->>X: Open, bind, listen and register, stopping at the first error
>
> — [`sad.md §6, runtime, abridged`](../sad.md)

> Network.Listening_Sockets handles socket creation, binding, listening, poll registration, non-blocking acceptance and closure. It cleans up partial setup on failure. Its contracts describe the lifetime of the listening descriptor independently of the application Context and callback types.
>
> — [`adr/0004-isolate-listening-sockets-in-a-private-package.md §Decision outcome, ADR-0004, abridged`](../adr/0004-isolate-listening-sockets-in-a-private-package.md)

If a slice is incomplete or conflicts with code, open the linked source and follow it. Do not guess.

## Data delta

No DB changes.

> Invalid_Address and local Resources_Exhausted carry zero. Preserve kernel codes, including resource failures. Add Address_In_Use for EADDRINUSE in the shared converter for both directions (ADR-0006).
>
> — [`data-model.md §Entities, in-memory constraints, abridged`](../data-model.md)

## API contract

Internal — no API surface.

## Acceptance criteria

### AC-03 (US-01) — error

> **Given** another socket holds the requested address and port exclusively
> **When** the Application developer calls Listen there
> **Then** Listen returns Address_In_Use with the operating system error code.
>
> — [`spec.md §5, AC-03, verbatim`](../spec.md)

### AC-06 (US-02) — happy

> **Given** a listening socket and a free slot
> **When** the Manager accepts a connection
> **Then** the corresponding Server_Listener factory receives the remote IPv4 address, remote port and application Context exactly once and must supply a fresh non-null Listener to the Manager.
>
> — [`spec.md §5, AC-06, verbatim`](../spec.md)

### AC-10 (US-03) — error

> **Given** an active listening socket
> **When** the operating system reports an actual acceptance failure
> **Then** the corresponding Server_Listener receives Accept_Failed with the Error and its operating system code, and listening remains active.
>
> — [`spec.md §5, AC-10, verbatim`](../spec.md)

## Checklist

- [x] Add bind, listen and nonblocking accept bindings with documented Trusted contracts — `source/network-linux.adb`.
- [x] Decode peer octets and port in host order and preserve errno on failure — `source/network-linux.ads`, `source/network-linux.adb`, `testsuite/src/network-linux_tests.adb`.

## Edge cases

| Case | Behaviour |
|---|---|
| Empty queue | Distinguish would-block from real failures without returning a live descriptor |

## Definition of Done

- [x] Network.Linux_Tests checks bind conflict, empty queue, real failure and a loopback peer endpoint.
- [x] Check the constraints above and run `alr build` and `alr -C testsuite/ run` without regressions.
