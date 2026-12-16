---
id: "T14"
title: "Record Silver, regression and security evidence"
layer: "docs"
deps: ["T10", "T11", "T13"]
acs: ["AC-16", "AC-17"]
dod: "The client regression suite and separate Silver reports support evidence of 17 passing criteria, unchanged client results, all seven measured targets met and a completed security review."
files_hint: ["docs/features/network-server/verification.md"]
file: "docs/features/network-server/tasks/verification.md"
status: "done"
blocks: []
owner: "TBD lead"
estimate: "5h"
context_budget: "M"
step: "COMMIT"
---

# T14 — Record Silver, regression and security evidence

## Place in the sequence

- **Blocked by** T10 — Exercise admission failures and mixed shutdown · T11 — Build the standalone SPARK echo server · T13 — Measure descriptor lifetime and overload recovery
- **Blocks** None
- **Wave 11** — after prerequisites. Independent files.

## Why (user story)

> **As a** Library maintainer
> **I want** to verify the library and echo server example at Silver and run the existing client scenarios
> **So that** I can check both proof coverage and client behavior before release.
>
> — [`spec.md §4, US-06, verbatim`](../spec.md)

Compare first integrated and final results for all 17 criteria and N1–N7, including unchanged client scenarios.

## Inlined context

> The client milestone is complete. The next experiment is to demonstrate a
> working echo server while retaining the same proof standard. There is no external
> deadline or downstream compatibility commitment.
>
> — [`spec.md §1, approach, abridged`](../spec.md)

> | N1 Silver proof | Zero unproved checks, flow errors or flow warnings in the library and echo server example. No suppressed warnings or proof justifications. | Inspect proof reports for all non-generic units, dedicated proof instantiations of generic units and the example. Review sources and proof settings for suppressions. |
> | N2 Trusted boundary | Document 100% of Trusted contracts. Only operating system call bindings may be excluded from SPARK analysis. | Compare the trusted contract list with the bindings and all analysis exclusions. Verify that Manager and polling logic remain in scope. |
> | N6 Proof duration | Full library proof completes in at most 10 minutes on the maintainer’s machine. | Measure elapsed wall time with the project proof settings. Report example proof time separately. |
> - **Data classification:** confidential — payloads may contain sensitive application data. The library does not persist or log payloads or peer addresses.
> - **Security review:** Required because the server accepts inbound connections and exposes peer metadata to application code.
>
> — [`spec.md §6, quality constraints, abridged`](../spec.md)

> | R6 | Address_In_Use may break exhaustive case statements over Error_Kind. | Low | Update Description, compile client code and run the original scenarios. | Library maintainer |
>
> — [`sad.md §11, risk controls, abridged`](../sad.md)

> ├── Network.Linux              System call bindings and error translation
> └── Network.Proof_Instantiation  Concrete Manager instance for proof
> examples/tcp_echo_server/      Host application and proof target
> testsuite/                     Client regression and server scenarios
>
> — [`sad.md §5, responsibilities, abridged`](../sad.md)

> The testsuite acts as the client of the extended library. The maintainer runs `alr -C testsuite/ run` from the repository root and checks the report against the original client expectations (US-06, AC-16).
>         alt Expected behavior including expected failures
>             C->>C: Count the scenario as passed
>         else Unexpected result or event sequence
>             C->>C: Record the failed scenario in the test results
>         end
>     end
>     C->>C: Print the test report
>     Note over C,S: AC-16 passes only if every original client scenario ran and passed
> **Static verification (AC-17).** Silver proof runs outside the execution of the scenarios. Check the library and echo server proof reports separately. Both must show zero unproved runtime checks.
>
> — [`sad.md §6, runtime, abridged`](../sad.md)

> Follow the tcp_client manifest and project file. Give the echo server its own Alire crate, `alire.toml` and `tcp_echo_server.gpr`. Pin the network dependency to `../..`. Use `src/tcp_echo_server.adb` as the main unit, Alire-generated configuration in `config/`, profile-specific objects under `.obj/` and the executable in `bin/`.
> Match the client's Ada 2022 build switches and GNATprove settings (`-j0`, `--level=1`, `--checks-as-errors=on`, `--warnings=error`). Verify the library, concrete proof instantiation and echo server, and run the regression testsuite. Measure the example proof time separately from the library proof (N6).
>
> — [`sad.md §7, build and verification, abridged`](../sad.md)

> The following scenarios use the targets and measurements from specification §6. Record the first integrated results and compare them with the final run using the same checks. Before merging, verify N1–N7, require 17 of 17 acceptance criteria and zero client regressions, and complete the security review.
>
> — [`sad.md §10, merge criteria, abridged`](../sad.md)

> Extend Network.Errors.Error_Kind and its English Description. Map EADDRINUSE to Address_In_Use centrally and retain the original code. Keep all other mappings unchanged.
>
> — [`adr/0006-map-address-in-use-in-the-shared-error-converter.md §Decision outcome, ADR-0006, abridged`](../adr/0006-map-address-in-use-in-the-shared-error-converter.md)

If a slice is incomplete or conflicts with code, open the linked source and follow it. Do not guess.

## Data delta

No DB changes.

## API contract

Internal — no API surface.

## Acceptance criteria

### AC-16 (US-06) — cross-context

> **Given** the library includes server support
> **When** the Library maintainer runs all existing client scenarios
> **Then** every scenario passes with its original behavioral expectations.
>
> — [`spec.md §5, AC-16, verbatim`](../spec.md)

### AC-17 (US-06) — happy

> **Given** the extended library and echo server example
> **When** the Library maintainer checks both at Silver
> **Then** both proof reports show zero unproved runtime checks.
>
> — [`spec.md §5, AC-17, verbatim`](../spec.md)

## Checklist

- [x] Compare first integrated and final results for all 17 criteria and N1–N7, including unchanged client scenarios — `docs/features/network-server/verification.md`.
- [x] Inventory Trusted bindings and exclusions, record separate proof times and complete the security review before merge — `docs/features/network-server/verification.md`.

## Edge cases

| Case | Behaviour |
|---|---|
| Missing client scenario or suppressed warning | Record a failed gate even when the remaining checks pass |

## Definition of Done

- [x] The client regression suite and separate Silver reports support evidence of 17 passing criteria, unchanged client results, all seven measured targets met and a completed security review.
- [x] Check the constraints above and run `alr build` and `alr -C testsuite/ run` without regressions.
