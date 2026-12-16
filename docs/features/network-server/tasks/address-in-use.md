---
id: "T1"
title: "Map EADDRINUSE in the shared converter"
layer: "domain"
deps: []
acs: ["AC-03", "AC-16"]
dod: "Test_Errors and Network.Linux_Tests verify the new kind, original code and nonempty description and all original client scenarios pass."
files_hint: ["source/network-errors.ads", "source/network-errors.adb", "source/network-linux.ads", "testsuite/src/test_errors.adb", "testsuite/src/network-linux_tests.adb"]
file: "docs/features/network-server/tasks/address-in-use.md"
status: "done"
blocks: ["T3"]
owner: "TBD lead"
estimate: "3h"
context_budget: "M"
step: "COMMIT"
---

# T1 — Map EADDRINUSE in the shared converter

## Place in the sequence

- **Blocked by** None
- **Blocks** T3 — Bind Linux listening and nonblocking accept operations
- **Wave 1** — ready to start. Serialize shared files with T3, T4, T5.

## Why (user story)

> **As a** Application developer
> **I want** to start listening on a numeric IPv4 address and port and receive the result immediately
> **So that** I can correct a failed start before processing events.
>
> — [`spec.md §4, US-01, verbatim`](../spec.md)

Extend Error_Kind and Description together with Network.Linux.To_Error.

## Inlined context

> If the requested address and port are already in use, the listen operation
> returns the new Error kind `Address_In_Use` with the operating system error code.
> This extends the closed set in the client specification (AC-09).
>
> — [`spec.md §1, approach, abridged`](../spec.md)

> | N1 Silver proof | Zero unproved checks, flow errors or flow warnings in the library and echo server example. No suppressed warnings or proof justifications. | Inspect proof reports for all non-generic units, dedicated proof instantiations of generic units and the example. Review sources and proof settings for suppressions. |
>
> — [`spec.md §6, quality constraints, abridged`](../spec.md)

> | R6 | Address_In_Use may break exhaustive case statements over Error_Kind. | Low | Update Description, compile client code and run the original scenarios. | Library maintainer |
>
> — [`sad.md §11, risk controls, abridged`](../sad.md)

> ├── Network.Errors             Error kinds including Address_In_Use
> ├── Network.Linux              System call bindings and error translation
>
> — [`sad.md §5, responsibilities, abridged`](../sad.md)

>             else Bind reports an exclusively occupied endpoint
>                 X-->>S: Report the operating system error
>                 S->>X: Close the new socket
>                 S-->>C: Return Address_In_Use with the original code
>
> — [`sad.md §6, runtime, abridged`](../sad.md)

> Extend Network.Errors.Error_Kind and its English Description. Map EADDRINUSE to Address_In_Use centrally and retain the original code. Keep all other mappings unchanged.
>
> — [`adr/0006-map-address-in-use-in-the-shared-error-converter.md §Decision outcome, ADR-0006, abridged`](../adr/0006-map-address-in-use-in-the-shared-error-converter.md)

If a slice is incomplete or conflicts with code, open the linked source and follow it. Do not guess.

## Data delta

No DB changes.

> Invalid_Address and local Resources_Exhausted carry zero. Preserve kernel codes, including resource failures. Add Address_In_Use for EADDRINUSE in the shared converter for both directions (ADR-0006).
>
> — [`data-model.md §Entities, in-memory constraints, abridged`](../data-model.md)

## API contract

> Add Address_In_Use to Error_Kind with a nonempty English Description. The shared converter maps EADDRINUSE in both directions and preserves all other mappings (ADR-0006). Callers with exhaustive case statements must cover the new literal.
>
> — [`contracts/public-api.md §Register a server, Ada contract, abridged`](../contracts/public-api.md)

## Acceptance criteria

### AC-03 (US-01) — error

> **Given** another socket holds the requested address and port exclusively
> **When** the Application developer calls Listen there
> **Then** Listen returns Address_In_Use with the operating system error code.
>
> — [`spec.md §5, AC-03, verbatim`](../spec.md)

### AC-16 (US-06) — cross-context

> **Given** the library includes server support
> **When** the Library maintainer runs all existing client scenarios
> **Then** every scenario passes with its original behavioral expectations.
>
> — [`spec.md §5, AC-16, verbatim`](../spec.md)

## Checklist

- [x] Extend Error_Kind and Description together with Network.Linux.To_Error — `source/network-errors.adb`.
- [x] Check exhaustive cases and compare all existing mappings — `source/network-errors.ads`, `source/network-errors.adb`, `source/network-linux.ads`, `testsuite/src/test_errors.adb`, `testsuite/src/network-linux_tests.adb`.

## Edge cases

| Case | Behaviour |
|---|---|
| Other errno | Keep its original kind and code |

## Definition of Done

- [x] Test_Errors and Network.Linux_Tests verify the new kind, original code and nonempty description and all original client scenarios pass.
- [x] Check the constraints above and run `alr build` and `alr -C testsuite/ run` without regressions.
