---
status: Draft
owner: "Max Reznik"
reviewers: ["Max Reznik"]
updated_at: "2026-12-11"
feature_size: "S"
---

# Spec — network-spark

> **Glossary:** [CONTEXT](../../../CONTEXT.md) (repo-root; no feature-level CONTEXT.md)
> **Reference module / docs / channels used:** `docs/idea-brief.md` (accepted interview brief, 2026-12-11); read-only prototype `topic/update` @ ee96897 (`source/network-streams.ads`, `source/network-managers.ads`, `tests/src/tests-connect.adb`); `AGENTS.md`.

## 1. Context

Ada code that talks to the network through the socket package shipped with the compiler must expect an exception from most setup and I/O calls, so it is either unreliable or full of exception blocks, and none of it can be formally proved. The first user is the Library maintainer, who wants an asynchronous network library whose own code and whose users' code can be proved; later users are Application developers in the owner's projects and, eventually, other Ada/SPARK developers (brief §2, §3).

There is no external trigger or deadline. The owner wants to try SPARK now, and a non-SPARK prototype (outgoing TCP over IPv4 on Linux) already exists and has taught some lessons (brief §4).

Committed approach: a library written entirely in SPARK and proved at the Silver level, that reports every failure as an Error kind value instead of an exception and delivers connection and Stream events to application Listeners, with all access to global resources going through the application's Context. The first increment is a thin end-to-end slice: an outgoing connection, a write, a read until the peer ends the stream, and a close. It was chosen because a limited search found no general-purpose, asynchronous, operating-system-socket library for Ada with proved code (the only proved TCP work found is an embedded stack translation for one board), and because the sharpest failure mode found by an independent review is a "vacuous Silver": trusted contracts on operating-system calls that hide real failures behind a green proof, so the list of trusted contracts is made explicit (owner-accepted, 2026-12-11).

Traceability:
- Direction, scope, constraints and risks: `docs/idea-brief.md` §5–§7 (owner-accepted 2026-12-11). Owner-required constraints carried forward to design: the whole library in SPARK including the internal manager/poll core; formal containers from `sparklib` (these take precedence over the `AGENTS.md` note on predefined Ada containers); the `AGENTS.md` rules Ada 2022, no `null;` exception handlers, no extra subtype conversions, no Indefinite containers; v1 on Linux with epoll.
- Prior art (researcher fact-check, 2026-12-11): AdaCore Http_Cyclone (https://github.com/AdaCore/Http_Cyclone) is a partial SPARK translation of an embedded TCP stack for one STM32 board, with C bindings outside SPARK; no SPARK socket crate for a desktop OS was found on Alire or GitHub in a limited search. `GNAT.Sockets` documents `Socket_Error` for most setup and I/O calls (gcc `g-socket.ads`, master, fetched 2026-12-11); `Connect_Socket`/`Accept_Socket` have non-raising variants with a `Status` parameter, `Send_Socket`/`Receive_Socket` do not.
- Failure modes (devils-advocate review of the brief and the prototype, 2026-12-11): trusted OS-call contracts hiding failures; one-shot readiness notifications that stall a Listener; a read result that does not distinguish end of stream, "try again" and error; peer reset leaving a connection half-closed and leaking its descriptor; events delivered during or after the closing callback. Each is covered by an AC or NFR below.
- Prototype behaviour reused as the reference scenario: `Tests.Connect.First` (connect, write, read until end of stream, close).
- Owner decisions from the specify walk (2026-12-11), constraints for design:
  - Once the Application developer hands a Listener to the Manager, the application has no further access to it; the Manager owns Listeners and Streams.
  - Listener callbacks receive the Stream and the Context as parameters, never as pointers or references.
  - The Context has no formal subprograms, so a proof instantiation with an arbitrary Context is representative of every application (US-07).
  - Formal containers from `sparklib` must hold the Listeners and Streams the Manager owns; design verifies this with an instantiation checked by the proof tool.
  - No callback runs while another callback is running (AC-16).
- Decision override: brief §8 row 4 (is the Context practical for real resources) is not kept as an open question — rationale: the Context exists precisely to hold real resources; the owner sees no open question there (2026-12-11).
- Decision override: brief §6 risk on the cost of class-wide contracts for dispatching calls is not tracked — rationale: the owner does not consider proof cost an open question for this experiment (2026-12-11).
- Decision override: no fallback is recorded for `sparklib` containers — rationale: the owner states the formal containers can store any element, including Listener access values (2026-12-11).

## 2. Goals

- The whole library is proved at the Silver level, and the set of trusted contracts on which that proof rests is listed and reviewable.
- An Application developer can write a client that connects, writes, reads and closes without a single exception handler, and can prove that client code at the Silver level too.
- Every failure reaches the application as an Error kind value, and every connection reaches exactly one terminal event, so no connection is silently stalled or leaked.

## 3. Non-goals

- Accepting incoming connections (server side) — excluded from v1 by owner decision; the outgoing slice is enough to expose the ownership risk first (brief §5).
- IPv6 and host names — v1 accepts only a textual numeric IPv4 address and port; name resolution blocks the caller and adds another trusted boundary (owner decision, 2026-12-11).
- Operating systems other than Linux and other event-notification mechanisms — one platform keeps the trusted boundary small (brief §5).
- A connect timeout taken from a clock in the Context — deferred by owner decision (2026-12-11); in v1 a connect attempt ends when the operating system gives up.
- Gold-level (functional correctness) proofs — too costly for a first experiment; v1 targets Silver (brief §5, §7).
- API stability and publication to the public crate index — v1 is an experiment with no external users (brief §5).

## 4. User stories

### US-01: Connect to an IPv4 peer

**As an** Application developer
**I want** to start an outgoing connection to a textual numeric IPv4 address and port and learn the outcome (connected or rejected) as an event on my Listener
**So that** no call blocks and no call raises an exception

### US-02: Exchange bytes over a Stream

**As an** Application developer
**I want** to write and read through a Stream when my Listener is told it is ready, accepting partial writes and reads, where a readiness event comes once per transition to ready and my Listener reads until no data is left
**So that** I can move payloads larger than one call without polling

### US-03: Close and observe the end

**As an** Application developer
**I want** a separate end event for each direction of a Stream (input closed, output closed) and one common closed event once both directions are closed, including when the peer ends or resets the connection
**So that** I can react to a half-closed connection, resources are released, no readiness event arrives for a direction after it is closed, and no event at all arrives after closed

### US-04: Handle failures as values

**As an** Application developer
**I want** every failure reported as an Error kind with the operating-system error code, and a function that gives a human-readable description of each Error kind
**So that** I can branch on the kind without exception handlers and still log a readable message

### US-05: Reach application state through Context

**As an** Application developer
**I want** every callback to receive my Context
**So that** my Listener code reaches application state without global variables

### US-06: Prove my client code

**As an** Application developer
**I want** to run the proof tool over my Listener and client code, including my instantiation of the library, and reach Silver without writing exception handlers
**So that** the no-exception guarantee extends to my application

### US-07: Prove the library at Silver

**As a** Library maintainer
**I want** the proof tool to report Silver for every non-generic library unit and for a dedicated proof instantiation of every generic library unit (kept in the library, with an arbitrary Context), with every trusted contract listed in one reviewable place
**So that** it is clear what the Silver claim covers and it does not depend on any particular application

### US-08: Check against a real peer

**As a** Library maintainer
**I want** a testsuite scenario that runs the connect → write → read until end → close slice against a real loopback peer
**So that** the proved behaviour and the real behaviour agree

## 5. Acceptance criteria

### AC-01 (US-01) — happy path

**Given** an Application developer has a Manager and a Listener, and a peer is listening on a loopback port
**When** the Application developer calls Connect with the text "127.0.0.1:<that port>" and lets the Manager process events
**Then** Connect returns at once without an error and without blocking, and the Listener receives connected exactly once together with a Stream it can use

### AC-02 (US-01) — error

**Given** an Application developer has a Manager and a Listener
**When** the Application developer calls Connect with text that is not a numeric IPv4 address with a port (a host name such as "localhost:80", an out-of-range octet such as "300.1.1.1:80", a missing port such as "127.0.0.1", or a port outside the valid range)
**Then** Connect returns the Error kind "invalid address" at once, no connection is attempted, and the Listener receives no event

### AC-03 (US-01, US-04) — error

**Given** nothing is listening on a loopback port
**When** the Application developer calls Connect with that address and lets the Manager process events
**Then** the Listener receives rejected exactly once with the Error kind "refused" and the operating-system error code, and receives neither connected nor a Stream

### AC-04 (US-02) — happy path (partial write)

**Given** a connected Stream whose peer is not reading yet, and a payload larger than the operating system accepts at once
**When** the Application developer writes the payload from the Listener's can write callback
**Then** each write reports how many bytes were accepted (possibly fewer than given, possibly none), the Listener receives can write again once more bytes can be accepted, and after the peer reads, every byte has arrived in the order written

### AC-05 (US-02) — error (read outcomes)

**Given** a connected Stream whose peer has sent data
**When** the Listener, on can read, reads until no data is left
**Then** every read reports exactly one of three distinguishable outcomes — bytes read, no data for now, or end of input — without the Listener having to infer it from a later event, and after "no data for now" the next arrival of data triggers can read again

### AC-06 (US-03) — domain invariant (end events)

**Given** any Stream
**When** either direction of the Stream is closed (by the peer, by a reset, or by the Application developer)
**Then** input closed and output closed each arrive at most once, no can read arrives after input closed, no can write arrives after output closed, and closed arrives exactly once, after both directions are closed, as the last event for that connection

### AC-07 (US-03, US-04) — error (peer reset)

**Given** a connected Stream
**When** the peer resets the connection
**Then** the library closes both directions itself with the Error kind "reset" and the operating-system error code, the Listener receives input closed, output closed and closed once each, and no open descriptor or Manager registration remains for that connection

### AC-08 (US-03) — happy path (graceful close)

**Given** a connected Stream whose peer has ended its output, and the Listener has received input closed
**When** the Application developer closes the output direction
**Then** the Listener receives output closed and then closed, and no open descriptor or Manager registration remains for that connection

### AC-09 (US-04) — error (failures as values)

**Given** the library proved at the Silver level
**When** the Library maintainer reviews the proof report
**Then** it shows that no exception can reach Application developer code for any outcome of an operating-system call that its trusted contract allows, including failure

**Given** an operating-system error code the library does not recognise
**When** it is turned into an Error kind
**Then** the kind is "other" and the numeric code is preserved

### AC-10 (US-04) — happy path (error description)

**Given** any Error kind
**When** the Application developer asks for its description
**Then** the library returns a non-empty, fixed, human-readable text and never raises an exception

### AC-11 (US-05) — cross-context (Context)

**Given** the Application developer's Context holds a counter that Listener callbacks increment
**When** the Manager processes events and calls the Listener callbacks
**Then** every callback receives the Context the Application developer passed to that processing call, the changes made by callbacks are visible to the Application developer after the call returns, and a Listener that touches a global variable instead of the Context fails the proof

### AC-12 (US-06) — authorization (ownership)

**Given** Listener code written by an Application developer
**When** that code uses a Stream after receiving closed for it, uses a Stream it does not own, or keeps using a Listener after handing it to the Manager
**Then** the code is rejected by the proof tool or the compiler before it runs, instead of failing at run time

### AC-13 (US-06) — happy path (client proof)

**Given** the example client in the testsuite, with its Listener and its instantiation of the library
**When** the Application developer runs the proof at the Silver level
**Then** the report shows zero unproved checks and the client contains no exception handler

### AC-14 (US-07) — domain invariant (honest trusted contracts)

**Given** the library sources
**When** the Library maintainer runs the proof over every non-generic library unit and over the dedicated proof instantiation of every generic library unit
**Then** the report shows zero unproved checks, no library code other than operating-system call bindings is excluded from the analysis, every trusted contract appears in the trusted-contract list with what it assumes, and no trusted contract promises success of an operating-system call that the operating-system documentation says can fail

### AC-15 (US-08) — happy path (end-to-end on loopback)

**Given** a loopback peer that receives bytes, replies, and then ends its output
**When** the testsuite runs the connect → write → read until end → close scenario
**Then** connected arrives before any Stream event, every byte written reaches the peer and every reply byte is read in order, and closed arrives exactly once as the last event; the exact interleaving of readiness events is not asserted

### AC-16 (US-02, US-03) — domain invariant (no re-entrant events)

**Given** a Listener callback is running
**When** new operating-system events arrive for any connection, or the callback itself writes to, reads from or closes its Stream
**Then** no other callback is called until the running one returns, and the pending events are delivered afterwards, still obeying AC-06

## 6. Non-functional requirements

| Aspect | Target | Measurement |
|---|---|---|
| N1 Proof completeness | 0 unproved checks at the Silver level in every non-generic library unit and in the dedicated proof instantiation of every generic library unit | proof report in CI |
| N2 Trusted boundary | 100% of trusted contracts in one list; only operating-system call bindings with trusted contracts are excluded from SPARK analysis, and every such unit is named in that list; all Manager and polling logic is analysed | list review + CI scan for units excluded from SPARK analysis |
| N3 No descriptor leak | after 1000 connect/close cycles on loopback, the process's open-descriptor count equals the count before the cycles | testsuite scenario |
| N4 Large payloads | a 1 MiB payload (larger than the socket buffer) is transferred intact in each direction | testsuite scenario |
| N5 Test stability | the end-to-end scenario (AC-15) passes 100 consecutive runs | repeated run in CI |
| N6 Proof time | full proof of the library ≤ 10 minutes on the maintainer's machine | wall-clock time recorded by CI |

## 6.1 Security / privacy

- **Data classification:** public — the library stores no data; it only moves bytes the application gives it.
- **Personal data touched:** none.
- **AuthZ/AuthN impact:** none — the library has no roles or permissions; Stream ownership is enforced before run time (AC-12).
- **Abuse cases:**
  - A hostile peer sends an endless stream of data: the library never buffers more than the array the Application developer passes to a read, so memory use stays bounded.
  - A peer resets the connection in the middle of a write: both directions are closed with the Error kind "reset" and resources are released (AC-07).
  - Descriptor exhaustion through many connections: Connect returns the Error kind "resources exhausted" instead of failing in an undefined way.
  - A malformed address text: Connect rejects it with "invalid address" before any attempt (AC-02).
- **Security review:** N/A — no new permission boundary and no personal data; the risky point is the trusted boundary to the operating system, covered by AC-14 and N2.

## 7. Metrics / KPIs

- **Unproved checks in the library** — baseline: not measured (prototype not in SPARK), target: 0 when the first slice is merged into main.
- **Trusted contracts present in the trusted-contract list** — baseline: 0% (prototype lists none), target: 100% when the first slice is merged into main.
- **Acceptance criteria passing** — baseline: 0 of 16, target: 16 of 16 when the first slice is merged into main.
- **Open-descriptor growth after 1000 connect/close cycles** — baseline: not measured (prototype leaks a descriptor on reset), target: 0 when the first slice is merged into main.

## 8. Open questions

None open. Resolved by the owner during specify (2026-12-11), recorded in §1 ¶4: ownership of Listeners and Streams, Stream/Context passing without pointers, Context without formal subprograms, `sparklib` containers holding owned elements (to be verified in design), and no re-entrant callbacks (AC-16). The brief's remaining items (trusted modelling of operating-system calls, error/address style) are settled by US-07/AC-14 and US-01/US-04.
