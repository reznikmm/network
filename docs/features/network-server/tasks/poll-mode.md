---
id: "T4"
title: "Register level-triggered input for listening sockets"
layer: "infra"
deps: ["T3"]
acs: ["AC-06", "AC-10"]
dod: "Network.Poll_Tests demonstrates repeated listening readiness and unchanged edge behavior for data sockets."
files_hint: ["source/network-linux.ads", "source/network-linux.adb", "source/network-polls.ads", "source/network-polls.adb", "testsuite/src/network-poll_tests.adb"]
file: "docs/features/network-server/tasks/poll-mode.md"
status: "done"
blocks: ["T5"]
owner: "TBD lead"
estimate: "4h"
context_budget: "M"
step: "COMMIT"
---

# T4 — Register level-triggered input for listening sockets

## Place in the sequence

- **Blocked by** T3 — Bind Linux listening and nonblocking accept operations
- **Blocks** T5 — Implement private listening socket ownership
- **Wave 3** — after prerequisites. Serialize shared files with T1, T3.

## Why (user story)

> **As a** Application developer
> **I want** to create a fresh Listener for each admitted connection
> **So that** I can reuse my existing Stream and event handling code.
>
> — [`spec.md §4, US-02, verbatim`](../spec.md)

Extend Add_Watch and Polls together with a listening mode and preserve existing callers.

## Inlined context

> One Manager handles both directions. The application supplies a fresh Listener
> for each admitted connection. That Listener receives the same events and Stream
> as an outgoing connection and follows the same close rules.
>
> — [`spec.md §1, approach, abridged`](../spec.md)

> | N2 Trusted boundary | Document 100% of Trusted contracts. Only operating system call bindings may be excluded from SPARK analysis. | Compare the trusted contract list with the bindings and all analysis exclusions. Verify that Manager and polling logic remain in scope. |
>
> — [`spec.md §6, quality constraints, abridged`](../spec.md)

> | R4 | Persistent resource errors can cause repeated immediate wakeups and failure callbacks. | Medium | Limit each ready listening socket to one attempt per wait. Exercise repeated failures and check progress on other sockets. | Library maintainer |
>
> — [`sad.md §11, risk controls, abridged`](../sad.md)

> ├── Network.Polls              Poll set and registration modes
> ├── Network.Linux              System call bindings and error translation
>
> — [`sad.md §5, responsibilities, abridged`](../sad.md)

> 4. Revisit the wait results for listening sockets only. Attempt one accept per ready listening socket. Complete each factory or failure callback before starting another.
>
> — [`sad.md §6, runtime, abridged`](../sad.md)

> Register listening sockets with EPOLLIN and omit EPOLLET. Preserve the existing edge mask for data connections. A ready listening socket gets one non-blocking accept attempt per wait. A would-block result means no connection is available. Report actual failures through Accept_Failed and keep the registration active. If capacity is exhausted after a successful accept, close the new descriptor before reporting Resources_Exhausted and skip the factory.
>
> — [`adr/0002-use-level-triggered-listening-sockets.md §Decision outcome, ADR-0002, abridged`](../adr/0002-use-level-triggered-listening-sockets.md)

If a slice is incomplete or conflicts with code, open the linked source and follow it. Do not guess.

## Data delta

No DB changes.

> The private listening socket uses level-triggered input. Attempt one non-blocking accept per ready listening socket per wait. Would-block ends the attempt silently. Report actual accept errors. At capacity, close the excess descriptor before reporting Resources_Exhausted. Otherwise Adopt registers the descriptor for edge-triggered connection events and closes it on registration failure before notification. None of these failure paths calls the factory (ADRs 0002–0004, SAD §§6.1–6.2).
>
> — [`data-model.md §Entities, in-memory constraints, abridged`](../data-model.md)

## API contract

Internal — no API surface.

## Acceptance criteria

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

- [x] Extend Add_Watch and Polls together with a listening mode and preserve existing callers — `source/network-linux.adb`.
- [x] Queue two peers and leave one pending across waits — `source/network-linux.ads`, `source/network-linux.adb`, `source/network-polls.ads`, `source/network-polls.adb`, `testsuite/src/network-poll_tests.adb`.

## Edge cases

| Case | Behaviour |
|---|---|
| Queue remains nonempty | Report input again without a new arrival |

## Definition of Done

- [x] Network.Poll_Tests demonstrates repeated listening readiness and unchanged edge behavior for data sockets.
- [x] Check the constraints above and run `alr build` and `alr -C testsuite/ run` without regressions.
