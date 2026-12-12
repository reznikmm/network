---
id: T5
title: "Bind the epoll calls with trusted contracts in Network.Linux"
layer: "infra"
deps: ["T4"]
blocks: ["T7"]
acs: ["AC-14"]
files_hint: ["source/network-linux.ads", "source/network-linux.adb", "testsuite/src/network-linux_tests.ads", "testsuite/src/network-linux_tests.adb"]
owner: "Max Reznik"
estimate: "S"
context_budget: "S"
status: "done"
step: "COMMIT"
---

<!-- The governing rule of this file: **inline the slice the task actually needs, name where it came
from, and keep the link as the fallback for when the slice turns out not to be enough.** A task is
self-contained: it carries its own context instead of sending the executing agent off to reconstruct it.

Every inlined chunk ends with a one-line **provenance signature**:
`<file> §<section>, <identifier>, verbatim|abridged` — e.g. `spec.md §5, AC-02, verbatim`,
`data-model.md §Entities, table order, abridged`. Never «see the spec».

**Inline budget.** Exactly what THIS task needs: only its own acceptance criteria, only the
data-model fields and endpoints it touches. Cut a long chunk to the essential, mark it `abridged`,
and link the full text. `context_budget` in the frontmatter carries the measured number, and an `L`
either gets split or gets its `# justified:` reason on that line — the `tasks` skill checks both.

**Divergence risk.** An inline is a snapshot taken at breakdown time; upstream can move after it.
The source always wins — which is exactly why every chunk carries a signature pointing at where the
truth lives.

**To the executing agent:** work from what is inlined here. If a slice is insufficient, ambiguous,
or contradicts the code in front of you, open the named file for the full text and follow that.
Do not invent the missing part. -->

# T5 — Bind the epoll calls with trusted contracts in Network.Linux

## Place in the sequence

- **Blocked by:** T4 — socket calls and errno mapping · **Blocks:** T7 — wrap the epoll set in Network.Polls · **Wave:** 3.
- **Lane:** shares `source/network-linux.ads/.adb` and `testsuite/src/network-linux_tests.*` with T4 — serialized.

## Why (user story)

> **As a** Library maintainer
> **I want** the proof tool to report Silver for every non-generic library unit and for a dedicated proof instantiation of every generic library unit (kept in the library, with an arbitrary Context), with every trusted contract listed in one reviewable place
> **So that** it is clear what the Silver claim covers and it does not depend on any particular application
>
> — `spec.md §4, US-07, verbatim` · full text: [spec.md](../spec.md)

This task adds the `epoll` half of the trusted-contract list.

## Inlined context

> the libc functions directly (`Import`, `Convention => C`): […] `epoll_create1`, `epoll_ctl` and `epoll_wait`. `errno` is read with `GNAT.OS_Lib.Errno`. Error codes and flags come from `System.OS_Constants`
>
> — `adr/0003, Decision outcome, abridged` · full text: [ADR-0003](../adr/0003-bind-the-kernel-through-one-trusted-package-with-direct-libc-imports.md)

> **Edge-triggered readiness, delivered through pending flags per slot** — `epoll` runs with `EPOLLET`
>
> — `sad.md §4, choice 4, abridged` · full text: [sad.md](../sad.md)

> The only failure that can happen while the Manager is open is `EINTR`: the kernel never restarts `epoll_wait` after a signal handler, and on Linux it also fails after a stop and continue […] `EBADF`, `EINVAL` and `EFAULT` would mean a library bug […] `Maximum_Timeout : constant Duration := 2_147_483.647;` — The largest wait epoll_wait accepts: (2 ** 31 - 1) milliseconds.
>
> — `contracts/public-api.md §5, Rules «Process_Events and a failing epoll_wait» + Maximum_Timeout, abridged` · full text: [public-api.md](../contracts/public-api.md)

> **Hard rule:** Contracts allow every documented failure (ADR-0003); each subprogram cites its manual page and its assumptions, including `Global => null`; review before merge
>
> — `sad.md §11, risk «Vacuous Silver», abridged` · full text: [sad.md](../sad.md)

Layout note (from the Linux headers, not upstream docs): on x86-64 `struct epoll_event` is packed (`uint32_t events; uint64_t data;`, 12 bytes); the record's representation clause must match it.

**Fallback:** insufficient or contradicted by the code → read the named file in full
([ADR-0003](../adr/0003-bind-the-kernel-through-one-trusted-package-with-direct-libc-imports.md) · [sad.md](../sad.md)). Do not guess.

## Data delta

No DB changes.

## API contract

Internal — no API surface (`private package Network.Linux`).

## Acceptance criteria

### AC-14 — domain invariant (honest trusted contracts)

> **Given** the library sources
> **When** the Library maintainer runs the proof over every non-generic library unit and over the dedicated proof instantiation of every generic library unit
> **Then** the report shows zero unproved checks (as defined in N1), no library code other than operating-system call bindings is excluded from the analysis, every trusted contract appears in the trusted-contract list with what it assumes, and no trusted contract promises success of an operating-system call that its Linux manual page says can fail
>
> — `spec.md §5, AC-14, verbatim` · full text: [spec.md](../spec.md)

## Checklist

- [ ] Spec: `epoll_create1` (with `EPOLL_CLOEXEC`), `epoll_ctl` add (`EPOLLIN | EPOLLOUT | EPOLLRDHUP | EPOLLET`, slot index in `data`) and delete, `epoll_wait` (timeout in milliseconds, events array supplied by the caller); each `Global => null`, failures allowed, manual page cited — `source/network-linux.ads`
- [ ] Body: imports and a packed `epoll_event` record with a size check — `source/network-linux.adb`
- [ ] Tests: create/close a set, register a loopback socket, wait with timeout 0 returns, a closed listening port reports error/hang-up flags — `testsuite/src/network-linux_tests.adb`

## Edge cases

| Case | Behaviour |
|---|---|
| `epoll_create1` fails with `EMFILE`/`ENFILE`/`ENOMEM` | failure with code; maps to `Resources_Exhausted` |
| `epoll_ctl` add fails with `ENOSPC` (watch limit) | failure with code; maps to `Resources_Exhausted` |
| `epoll_wait` fails with `EINTR` | allowed by the contract (caller treats it as no events) |

## Definition of Done

- [ ] the new `Network.Linux_Tests` cases pass in `alr -C testsuite/ run`
- [ ] `gnatprove` proves the spec of `Network.Linux` with 0 unproved checks; no postcondition promises success of an `epoll` call
- [ ] every Hard Rule inlined above still holds; `alr build` clean; `gnatformat` leaves no diff
