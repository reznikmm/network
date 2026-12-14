---
status: Accepted
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-12"
feature_size: "S"
ticket: "network-spark"
---

# 0003 — Bind the kernel through one trusted package with direct libc imports

- **Status:** Accepted
- **Date:** 2026-12-11
- **Deciders:** Max Reznik (Library maintainer), with Claude during the design walk
- **Amended:** 2026-12-12 — the errno to Error kind mapping moved into the analysed specification; `send` uses `MSG_NOSIGNAL`; the closed set of Error kinds from spec AC-09.
- **Amended:** 2026-12-12 (`api` stage) — the body imports the libc functions directly instead of using `GNAT.Sockets.Thin`, so that every unit of the library can be preelaborated (`Network.Generic_Managers` `Preelaborate`, `Manager` with `Preelaborable_Initialization`); the file was renamed from `0003-bind-the-kernel-through-one-trusted-package-on-gnat-sockets-thin.md`.
- **Amended:** 2026-12-13 (review 2026-12-12, F2, F8) — sockets are opened with `SOCK_NONBLOCK | SOCK_CLOEXEC` instead of `ioctl` (`FIONBIO`); releasing a socket is one trusted call, `Close_Socket` (`EPOLL_CTL_DEL`, drain of queued input, `close`); the body rejects targets other than x86-64 at compile time, since it lays out `struct epoll_event` as `sys/epoll.h` packs it there.

## Context

The library calls the Linux kernel (`socket`, `connect`, `getsockopt`, `recv`, `send`, `shutdown`, `close`, `epoll_*`, `errno`). The proof cannot see into these calls, so it rests on trusted contracts. The sharpest failure mode the spec names is a "vacuous Silver": trusted contracts that promise success the operating system does not guarantee, giving a green proof over hidden failures (spec §1). The owner has no SPARK experience yet and asked for the simplest option, with a body built on the GNAT packages under `GNAT.Sockets` instead of hand-written C imports and constants.

## Decision drivers

- SAD §1 QG-1 honest proof; spec N2: every trusted contract in one list, only operating-system call bindings excluded from analysis.
- Spec AC-14: no trusted contract promises success of a call that its documentation says can fail.
- Spec AC-09: an unrecognised operating-system code becomes Error kind "other" with the code preserved.
- Spec US-05: the Context is the only way Listener code reaches global state.
- Owner preference: simplest approach; reuse GNAT's socket internals (2026-12-11, replaced by the next driver on 2026-12-12).
- Preelaboration (owner, `api` stage, 2026-12-12): `Network.Generic_Managers` and `Network.Proof_Instantiation` are `Preelaborate` and `Manager` has `Preelaborable_Initialization`, so that an Application developer can instantiate the library and declare a Manager in a preelaborated unit. A preelaborated unit may depend, through its body too, only on preelaborated units; `GNAT.Sockets.Thin` is a child of `GNAT.Sockets`, which is not preelaborated, and `GNAT.Sockets.Thin_Common` uses types and the exception of `GNAT.Sockets` itself. A copy of the two units does not compile without most of `GNAT.Sockets`, keeps a library-level variable under a task lock (against SAD §8 «Global state») and brings GPL-3 runtime code into the crate (checked 2026-12-12).

## Considered options

1. **One Ada package with `Global => null` contracts** — `Network.Linux` specification in SPARK with trusted contracts; descriptors passed as parameters; body `SPARK_Mode => Off`.
2. **The same package with an abstract external `Kernel` state** — every call has `Global => (In_Out => Kernel)`, which then appears in the Global contracts of Connect, the event-processing call and the Application developer's code.
3. **A C shim with direct imports** — a C file returns `-errno`, and the Ada specification imports the functions with trusted contracts; no Ada body outside analysis, but a second language in the crate.

## Decision outcome

**Chosen:** Option 1, with a body (`SPARK_Mode => Off`) that imports the libc functions directly (`Import`, `Convention => C`): `socket` (with `SOCK_NONBLOCK | SOCK_CLOEXEC`), `connect`, `getsockopt`, `recv`, `send`, `shutdown`, `close`, `epoll_create1`, `epoll_ctl` and `epoll_wait`. `errno` is read with `GNAT.OS_Lib.Errno`. Error codes and flags come from `System.OS_Constants`; the IPv4 address record (`sockaddr_in`) is declared in the body with a representation clause, and its size is checked against `System.OS_Constants.SIZEOF_sockaddr_in`. `Network.Linux` then depends only on `Interfaces.C`, `System.OS_Constants` and `GNAT.OS_Lib`, which are `Pure` or `Preelaborate`, so it is `Preelaborate` itself (sketch compiled and proved, 2026-12-12). The first version of this decision (2026-12-11) built the body on `GNAT.Sockets.Thin` and `GNAT.Sockets.Thin_Common`; that blocks preelaboration (decision drivers). The mapping from `errno` to the closed set of Error kinds (spec AC-09; table in SAD §8) is an expression function in the SPARK specification over named numbers from `System.OS_Constants` (plus local named numbers for `ENFILE` and `ENOSPC`, which that unit does not define), so the proof tool analyses it; the body only reads `errno` right after each call. `send` is called with `MSG_NOSIGNAL`, so a write to a reset connection returns `EPIPE` instead of raising `SIGPIPE`. It is the simplest to write and review, keeps the Context the only global path visible to Application developers, and makes the specification itself the single trusted-contract list. Option 2 is the usual SPARK way to model input-output, and it was rejected for that reason only in this context: its `Kernel` state belongs to the library, not to the Context, and would appear as a second global path next to the Context in the contracts of the Application developer's code (against CONTEXT.md and spec US-05); the owner also chose option 1 as the simpler start for a first SPARK project. Option 3 adds a second language.

## Consequences

**Positive**
- One reviewable file: the `Network.Linux` specification is the trusted-contract list; each subprogram names the system call, the documented failures it allows, and what it assumes.
- A CI scan can fail the build if `SPARK_Mode => Off` appears in any other unit (spec N2).
- No C code in the crate; error codes and flags come from GNAT.
- Every unit of the library can be preelaborated, so the Application developer may instantiate it and declare a Manager in a preelaborated unit.

**Negative**
- `Global => null` is itself an assumption ("the call affects only the kernel object named by its descriptor"); it must be written in the list.
- `System.OS_Constants` is a GNAT-internal unit (used by the specification too, for the mapping) and may change between GNAT versions (SAD §11).
- The `sockaddr_in` layout and the C profiles of the imported functions are written by hand for Linux; a mistake there is outside the proof and shows only in the testsuite (spec AC-15).
- `errno` must be read immediately after each call inside the body; a missed read would report a wrong Error kind.

**Neutral**
- Switching the body to a C shim later changes only the body of `Network.Linux`, not its specification.

## Links

- Spec: [[../spec.md]] AC-09, AC-14, N2, §1
- SAD: [[../sad.md]] §4, §5, §8, §11
- Related ADR: [[0004-deliver-edge-triggered-readiness-through-pending-flags-per-slot]]
