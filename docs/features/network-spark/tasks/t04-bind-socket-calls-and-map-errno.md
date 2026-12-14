---
id: T4
title: "Bind the socket calls with trusted contracts and map errno to Error kinds in Network.Linux"
layer: "infra"
deps: ["T1", "T2"]
blocks: ["T5", "T8"]
acs: ["AC-09", "AC-14"]
files_hint: ["source/network-linux.ads", "source/network-linux.adb", "testsuite/src/network-linux_tests.ads", "testsuite/src/network-linux_tests.adb"]
owner: "Max Reznik"
estimate: "M"
context_budget: "M"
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

# T4 — Bind the socket calls with trusted contracts and map errno to Error kinds in Network.Linux

## Place in the sequence

- **Blocked by:** T1 — Error kinds, T2 — address parser (connect takes the parsed address) · **Blocks:** T5 — epoll calls, T8 — open and abandon a connection · **Wave:** 2.
- **Lane:** shares `source/network-linux.ads/.adb` with T5 — serialized (T4 first).

## Why (user story)

> **As a** Library maintainer
> **I want** the proof tool to report Silver for every non-generic library unit and for a dedicated proof instantiation of every generic library unit (kept in the library, with an arbitrary Context), with every trusted contract listed in one reviewable place
> **So that** it is clear what the Silver claim covers and it does not depend on any particular application
>
> — `spec.md §4, US-07, verbatim` · full text: [spec.md](../spec.md)

This task writes the socket half of the trusted-contract list and the analysed errno mapping.

## Inlined context

> **Chosen:** Option 1, with a body (`SPARK_Mode => Off`) that imports the libc functions directly (`Import`, `Convention => C`): `socket`, `connect`, `getsockopt`, `recv`, `send`, `shutdown`, `close`, `ioctl` (`FIONBIO`), `epoll_create1`, `epoll_ctl` and `epoll_wait`. `errno` is read with `GNAT.OS_Lib.Errno`. Error codes and flags come from `System.OS_Constants`; the IPv4 address record (`sockaddr_in`) is declared in the body with a representation clause, and its size is checked against `System.OS_Constants.SIZEOF_sockaddr_in`. `Network.Linux` then depends only on `Interfaces.C`, `System.OS_Constants` and `GNAT.OS_Lib`, which are `Pure` or `Preelaborate`, so it is `Preelaborate` itself […] The mapping from `errno` to the closed set of Error kinds (spec AC-09; table in SAD §8) is an expression function in the SPARK specification over named numbers from `System.OS_Constants` (plus local named numbers for `ENFILE` and `ENOSPC`, which that unit does not define), so the proof tool analyses it; the body only reads `errno` right after each call. `send` is called with `MSG_NOSIGNAL`, so a write to a reset connection returns `EPIPE` instead of raising `SIGPIPE`.
>
> — `adr/0003, Decision outcome, abridged` · full text: [ADR-0003](../adr/0003-bind-the-kernel-through-one-trusted-package-with-direct-libc-imports.md)

> refused ← `ECONNREFUSED`; unreachable ← `ENETUNREACH`, `EHOSTUNREACH`, `ENETDOWN`, `EHOSTDOWN`; timed out ← `ETIMEDOUT`; reset ← `ECONNRESET`, `EPIPE`, `ECONNABORTED`; resources exhausted ← `EMFILE`, `ENFILE`, `ENOBUFS`, `ENOMEM`, `ENOSPC` (an `epoll` watch limit hit by Connect); invalid address only from the address parser (code 0); other ← every other code, kept as is. […] plus local named numbers for `ENFILE` (23) and `ENOSPC` (28), which `System.OS_Constants` does not define (values from Linux `errno.h`); so it is analysed
>
> — `sad.md §8, Operating-system codes to Error kinds, abridged` · full text: [sad.md](../sad.md)

> **Hard rule (N2):** 100% of trusted contracts in one list; only operating-system call bindings with trusted contracts are excluded from SPARK analysis, and every such unit is named in that list; all Manager and polling logic is analysed
>
> — `spec.md §6, N2, abridged` · full text: [spec.md](../spec.md)

> **Hard rule:** Contracts allow every documented failure (ADR-0003); each subprogram cites its manual page and its assumptions, including `Global => null`; review before merge
>
> — `sad.md §11, risk «Vacuous Silver», abridged` · full text: [sad.md](../sad.md)

> **Hard rule:** the `sockaddr_in` layout and the C profiles of the imported libc functions are written by hand […] the body checks the record size against `SIZEOF_sockaddr_in`
>
> — `sad.md §11, risk «System.OS_Constants», abridged` · full text: [sad.md](../sad.md)

> **Hard rule:** The Context is the only global path: Listener primitives and trusted kernel calls have `Global => null`; the library declares no library-level variables
>
> — `sad.md §8, Global state, verbatim` · full text: [sad.md](../sad.md)

**Fallback:** insufficient or contradicted by the code → read the named file in full
([sad.md](../sad.md) · [ADR-0003](../adr/0003-bind-the-kernel-through-one-trusted-package-with-direct-libc-imports.md) · [public-api.md](../contracts/public-api.md)). Do not guess.

## Data delta

No DB changes.

## API contract

Internal — no API surface (`private package Network.Linux`, `Preelaborate`; its specification is the trusted-contract list, reviewed by the Library maintainer).

## Acceptance criteria

### AC-09 — error (failures as values)

> **Given** the library proved at the Silver level
> **When** the Library maintainer reviews the proof report
> **Then** it shows that no exception can reach Application developer code for any outcome of an operating-system call that its trusted contract allows, including failure
>
> **Given** an operating-system error code the library does not recognise
> **When** it is turned into an Error kind
> **Then** the kind is "other" and the numeric code is preserved
>
> The Error kinds of v1 form a closed set: "invalid address", "refused", "unreachable" (network or host), "timed out", "reset", "resources exhausted", "other". Design fixes which operating-system codes map to each kind.
>
> — `spec.md §5, AC-09, verbatim` · full text: [spec.md](../spec.md)

### AC-14 — domain invariant (honest trusted contracts)

> **Given** the library sources
> **When** the Library maintainer runs the proof over every non-generic library unit and over the dedicated proof instantiation of every generic library unit
> **Then** the report shows zero unproved checks (as defined in N1), no library code other than operating-system call bindings is excluded from the analysis, every trusted contract appears in the trusted-contract list with what it assumes, and no trusted contract promises success of an operating-system call that its Linux manual page says can fail
>
> — `spec.md §5, AC-14, verbatim` · full text: [spec.md](../spec.md)

## Checklist

- [ ] Spec `private package Network.Linux` (`Preelaborate`, `SPARK_Mode`): a descriptor type, the errno mapping expression function (`ENFILE`/`ENOSPC` as local named numbers), and one subprogram per socket call — open a non-blocking IPv4 stream socket (`socket` + `ioctl FIONBIO`), `connect` (taking `Network.Addresses` values), `getsockopt SO_ERROR`, `recv`, `send` with `MSG_NOSIGNAL`, `shutdown` (read / write / both), `close`; each `Global => null`, an `Optional_Error`-style or result-code output whose postcondition allows every failure listed in its manual page, and a comment naming the manual page and every assumption — `source/network-linux.ads`
- [ ] Body `SPARK_Mode => Off`: `Import`/`Convention => C`, `sockaddr_in` with a representation clause and a size check against `SIZEOF_sockaddr_in`, `errno` read right after each call — `source/network-linux.adb`
- [ ] Tests in a public testsuite child whose body `with`s `Network.Linux`: mapping table (each listed code → its kind; an unknown code such as 9999 → `Other` with 9999), socket open/close on loopback, connect to a closed loopback port returns `EINPROGRESS` or `ECONNREFUSED` — `testsuite/src/network-linux_tests.ads/.adb`
- [ ] Review each subprogram against its Linux manual page; list the pages in the PR description

## Edge cases

| Case | Behaviour |
|---|---|
| unknown errno (e.g. 9999) | `Other`, code 9999 preserved |
| `EINPROGRESS` from a non-blocking `connect` | not a failure: connect in progress |
| `EAGAIN`/`EWOULDBLOCK` from `recv`/`send` | "try again", distinguishable by the caller from a failure |
| `send` to a reset peer | `EPIPE` (no `SIGPIPE`), maps to `Reset` |
| `EINTR` from `connect`/`close` | allowed by the contract; never promised away |

## Definition of Done

- [ ] `Network.Linux_Tests` passes in `alr -C testsuite/ run`
- [ ] `gnatprove` proves the spec of `Network.Linux` (mapping included) with 0 unproved checks; the body is the only `SPARK_Mode => Off` in `source/`
- [ ] no postcondition promises success of a call that its manual page says can fail (checked against each page)
- [ ] every Hard Rule inlined above still holds; `alr build` clean; `gnatformat` leaves no diff
