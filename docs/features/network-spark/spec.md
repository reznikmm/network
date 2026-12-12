---
status: Draft
owner: "Max Reznik"
reviewers: ["Max Reznik"]
updated_at: "2026-12-12"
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
- Direction, scope, constraints and risks: `docs/idea-brief.md` §5–§7 (owner-accepted 2026-12-11). Owner-required constraints carried forward to design: the whole library in SPARK including the internal manager/poll core; no `sparklib` container in v1 (see the container decision below); the `AGENTS.md` rules Ada 2022, no `null;` exception handlers, no extra subtype conversions, no Indefinite containers; v1 on Linux with epoll.
- Prior art (researcher fact-check, 2026-12-11): AdaCore Http_Cyclone (https://github.com/AdaCore/Http_Cyclone) is a partial SPARK translation of an embedded TCP stack for one STM32 board, with C bindings outside SPARK; no SPARK socket crate for a desktop OS was found on Alire or GitHub in a limited search. `GNAT.Sockets` documents `Socket_Error` for most setup and I/O calls (gcc `g-socket.ads`, master, fetched 2026-12-11); `Connect_Socket`/`Accept_Socket` have non-raising variants with a `Status` parameter, `Send_Socket`/`Receive_Socket` do not.
- Failure modes (devils-advocate review of the brief and the prototype, 2026-12-11): trusted OS-call contracts hiding failures; one-shot readiness notifications that stall a Listener; a read result that does not distinguish end of stream, "try again" and error; peer reset leaving a connection half-closed and leaking its descriptor; events delivered during or after the closing callback. Each is covered by an AC or NFR below (a read does not itself tell these cases apart: input closed carries the reason, AC-05).
- Prototype behaviour reused as the reference scenario: `Tests.Connect.First` (connect, write, read until end of stream, close).
- Owner decisions from the specify walk (2026-12-11), constraints for design:
  - Once the Application developer hands a Listener to the Manager, the application has no further access to it; the Manager owns Listeners and Streams.
  - Listener callbacks receive the Stream and the Context as parameters, never as pointers or references.
  - The Context has no formal subprograms, so a proof instantiation with an arbitrary Context is representative of every application (US-07).
  - v1 uses no `sparklib` container: the Manager keeps the Listeners and connections it owns in a bounded array of slots whose capacity is fixed when the Manager is created (clarify, 2026-12-12). A `sparklib` or library-own container may be added later; `Ada.Containers` and Indefinite containers stay excluded.
  - No callback runs while another callback is running (AC-16).
  - Close input does not discard input: the input direction stays open until input closed is delivered, the Listener reads everything received until a read returns zero bytes (data arriving after the call included), and input closed follows once a read returns zero bytes; if the callback that called close input returns before a read returned zero bytes, the Listener receives can read after it (design, 2026-12-12); close (both directions) still discards unread data so that every connection reaches closed even when its Listener stops reading (OQ-3 of `contracts/public-api.md`, owner decision, specify 2026-12-12). Fact behind it (loopback check on Linux, 2026-12-12): the operating system's read shutdown sends nothing to the peer, keeps accepting data from it, and still lets the application read data already received.
- Decision override: brief §8 row 4 (is the Context practical for real resources) is not kept as an open question — rationale: the Context exists precisely to hold real resources; the owner sees no open question there (2026-12-11).
- Decision override: brief §6 risk on the cost of class-wide contracts for dispatching calls is not tracked — rationale: the owner does not consider proof cost an open question for this experiment (2026-12-11).
- Decision override: the `sparklib` container requirement is dropped for v1 — rationale: design (ADR-0001) keeps Listeners in a bounded slot array; the owner may add a `sparklib` or own container later (clarify, 2026-12-12).

## 2. Goals

- The whole library is proved at the Silver level, and the set of trusted contracts on which that proof rests is listed and reviewable.
- An Application developer can write a client that connects, writes, reads and closes without a single exception handler, and can prove that client code at the Silver level too.
- Every failure reaches the application as an Error kind value, and every connection reaches exactly one terminal event (rejected or closed, never both), so no connection is leaked and no reference to a released connection remains; the library does not guarantee that a connection makes progress.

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
**So that** Connect returns without waiting for the connection to complete or be rejected, and no call raises an exception

### US-02: Exchange bytes over a Stream

**As an** Application developer
**I want** to write and read through a Stream when my Listener is told it is ready, accepting partial writes and reads, where a readiness event comes at least once per transition to ready and may also come when nothing is ready (a read or write after it then returns zero bytes), and my Listener reads until a read returns zero bytes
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
**I want** a testsuite scenario that runs the connect → write → read until end → close slice against a real loopback peer (written outside the library, running in the same test process)
**So that** the proved behaviour and the real behaviour agree

## 5. Acceptance criteria

### AC-01 (US-01) — happy path

**Given** an Application developer has a Manager and a Listener, and a peer is listening on a loopback port
**When** the Application developer calls Connect with the text "127.0.0.1:<that port>" and lets the Manager process events
**Then** Connect returns at once without an error and without blocking, and the Listener receives connected exactly once together with a Stream it can use

### AC-02 (US-01) — error

**Given** an Application developer has a Manager and a Listener
**When** the Application developer calls Connect with text that is not a numeric IPv4 address with a port (a host name such as "localhost:80", an out-of-range octet such as "300.1.1.1:80", a missing port such as "127.0.0.1", a port outside 1..65535 such as "127.0.0.1:0", an octet with a leading zero such as "127.0.0.01:80", or any surrounding or inner whitespace); the accepted form is exactly four decimal octets 0..255 without leading zeros, separated by dots, then a colon and a decimal port 1..65535 without leading zeros
**Then** Connect returns the Error kind "invalid address" with operating-system code 0 at once, no connection is attempted, the Listener is not handed to the Manager (the Application developer still holds it), and the Listener receives no event

### AC-02b (US-01, US-04) — error (no free resources)

**Given** the Manager has no free slot for a new connection, or the operating system has no free descriptor
**When** the Application developer calls Connect with a valid address
**Then** Connect returns the Error kind "resources exhausted" at once (with the operating-system error code when the operating system reported it), the Listener is not handed to the Manager, and the Listener receives no event; besides "invalid address" and "resources exhausted", Connect itself returns only the Error kind of a connect failure the operating system reports at once (for example "unreachable" when there is no route), with the same effect: the Listener stays with the Application developer and receives no event; every connect failure the operating system reports later arrives as rejected

### AC-03 (US-01, US-04) — error

**Given** nothing is listening on a loopback port
**When** the Application developer calls Connect with that address and lets the Manager process events
**Then** exactly one of two outcomes happens, depending on when the operating system reports the refusal: either Connect itself returns the Error kind "refused" with the operating-system error code, and the Listener is not handed to the Manager and receives no event; or the Listener receives rejected exactly once with the Error kind "refused" and the operating-system error code, and receives neither connected nor a Stream; rejected is the terminal event of that connection (no closed follows it), and the Manager releases the Listener after the rejected callback returns

### AC-04 (US-02) — happy path (partial write)

**Given** a connected Stream whose peer is not reading yet, and a payload larger than the operating system accepts at once
**When** the Application developer writes the payload from the Listener's can write callback
**Then** at least one write accepts fewer bytes than given or none (the scenario fails if this never happens, so the socket buffers are set small enough), each write returns at once without waiting for more room and reports only the number of bytes accepted (possibly fewer than given, possibly zero); zero means one of: no room for now, output closed, or a failed connection, and the write itself does not say which; if the output has ended or failed, output closed follows, carrying the Error kind and operating-system code for a failure; otherwise the Listener receives can write again at least once after more bytes can be accepted; can write may also come when no bytes can be accepted, and a write then returns zero; after the peer reads, every byte has arrived in the order written

### AC-05 (US-02) — error (read outcomes)

**Given** a connected Stream whose peer has sent data
**When** the Listener, on can read, reads until a read returns zero bytes
**Then** every read returns at once with the data already available, without waiting for more, and reports only the number of bytes read; zero bytes means one of: no data for now, end of input, or a failed connection, and the read itself does not say which; if the input has ended or failed, input closed follows (carrying the Error kind and operating-system code for a failure, or no error for a graceful end); otherwise the next arrival of data triggers can read again at least once; can read may also come when no data is available, and a read then returns zero bytes without ending the input

### AC-06 (US-03) — domain invariant (end events)

**Given** any Stream
**When** either direction of the Stream is closed (by the peer, by a reset, or by the Application developer)
**Then** input closed and output closed each arrive at most once, no can read arrives after input closed, no can write arrives after output closed, and closed arrives exactly once, after both directions are closed, as the last event for that connection, after which the Manager releases the Listener

### AC-07 (US-03, US-04) — error (peer reset)

**Given** a connected Stream
**When** the peer resets the connection
**Then** the library closes both directions itself, the Listener receives input closed and output closed, each carrying the Error kind "reset" and the operating-system error code, and then closed, once each, and no open descriptor or Manager registration remains for that connection

### AC-08a (US-03) — happy path (close operations)

**Given** a connected Stream
**When** the Application developer calls one of the three close operations — close input, close output, or close (both directions)
**Then** the operation returns at once without waiting for the peer, and after the running callback returns: for close output the Listener receives output closed; for close input, the input direction stays open until input closed is delivered: data the library has received stays readable, including data that arrives after the call, and reads work as in AC-05, also inside the callback that called close input (can read may come again without new data, as in AC-05), except that the first read returning zero bytes ends the input: input closed without error follows instead of a later can read; if the callback that called close input returns before a read returned zero bytes, the Listener receives can read after that callback, even when no new data has arrived, so that a read can end the input; if the connection fails first, input closed carries the Error kind as in AC-05 and AC-07; data that arrives after the call may still be read before input closed, and the Listener calls close to stop at once; a Listener that, after close input, neither reads until a read returns zero nor calls close may never receive closed for that connection, which is then released only by Shutdown (AC-18); a close output while input is still being read does not discard it; for close, unread data is discarded and the Listener receives input closed and output closed without any further can read; once both directions are closed, closed follows as in AC-06, whether or not the peer has ended its output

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

The Error kinds of v1 form a closed set: "invalid address", "refused", "unreachable" (network or host), "timed out", "reset", "resources exhausted", "other". Design fixes which operating-system codes map to each kind.

### AC-10 (US-04) — happy path (error description)

**Given** any Error kind
**When** the Application developer asks for its description
**Then** the library returns a non-empty, fixed, human-readable text and never raises an exception

### AC-11 (US-05) — cross-context (Context)

**Given** the Application developer's Context holds a counter that Listener callbacks increment
**When** the Manager processes events and calls the Listener callbacks
**Then** every callback receives the Context the Application developer passed to that processing call, the changes made by callbacks are visible to the Application developer after the call returns

### AC-13 (US-06) — happy path (client proof)

**Given** the example client in the testsuite, with its Listener and its instantiation of the library
**When** the Application developer runs the proof at the Silver level
**Then** the report shows zero unproved checks (as defined in N1) and the client contains no exception handler

### AC-14 (US-07) — domain invariant (honest trusted contracts)

**Given** the library sources
**When** the Library maintainer runs the proof over every non-generic library unit and over the dedicated proof instantiation of every generic library unit
**Then** the report shows zero unproved checks (as defined in N1), no library code other than operating-system call bindings is excluded from the analysis, every trusted contract appears in the trusted-contract list with what it assumes, and no trusted contract promises success of an operating-system call that its Linux manual page says can fail

### AC-15 (US-08) — happy path (end-to-end on loopback)

**Given** a loopback peer that receives bytes, replies, and then ends its output
**When** the testsuite runs the connect → write → read until end → close scenario
**Then** connected arrives before any Stream event, every byte written reaches the peer and every reply byte is read in order, and closed arrives exactly once as the last event; the exact interleaving of readiness events is not asserted

### AC-16 (US-02, US-03) — domain invariant (no re-entrant events)

**Given** a Listener callback is running
**When** new operating-system events arrive for any connection, or the callback itself writes to, reads from or closes its Stream
**Then** no other callback is called until the running one returns, and the pending events are delivered afterwards, still obeying AC-06

### AC-17 (US-01, US-02) — happy path (event processing)

**Given** an Application developer has a Manager with open connections
**When** the Application developer calls the Manager's event processing with a timeout
**Then** the call waits for operating-system events no longer than the timeout (a zero timeout means it does not wait), delivers every event available, including events caused by operations inside callbacks, and returns; Listener callbacks are called only inside event processing or Shutdown (AC-18), never inside Connect, a read, a write or a close operation

### AC-18 (US-03) — happy path (Manager shutdown)

**Given** a Manager with open or connecting connections
**When** the Application developer calls Shutdown on the Manager outside any callback
**Then** every connecting connection receives rejected and every connected Stream receives its outstanding end events and then closed, all obeying AC-06; every Listener is released, and no open descriptor (including the Manager's own polling descriptor) or Manager registration remains

## 6. Non-functional requirements

| Aspect | Target | Measurement |
|---|---|---|
| N1 Proof completeness | 0 unproved checks at the Silver level in every non-generic library unit and in the dedicated proof instantiation of every generic library unit; no proof-justification annotations (no check is marked as false positive or intentional) and no flow-analysis errors or warnings | proof report in CI |
| N2 Trusted boundary | 100% of trusted contracts in one list; only operating-system call bindings with trusted contracts are excluded from SPARK analysis, and every such unit is named in that list; all Manager and polling logic is analysed | list review + CI scan for units excluded from SPARK analysis |
| N3 No descriptor leak | after 1000 connect/close cycles on loopback, the process's open-descriptor count equals the count before the cycles; the cycles mix graceful close, peer reset and refused connect, and the Manager exists before the first count | testsuite scenario |
| N4 Large payloads | a 16 MiB payload (larger than the largest send buffer Linux grows to by default, `net.ipv4.tcp_wmem` maximum 4 MiB) is written from the client to the peer intact, with at least one partial or zero-byte write observed, and a 1 MiB payload is read from the peer intact (owner decision, `implement` stage, 2026-12-12: a 1 MiB write is accepted at once on loopback) | testsuite scenario |
| N5 Test stability | the end-to-end scenario (AC-15) passes 100 consecutive runs | repeated run in CI |
| N6 Proof time | full proof of the library ≤ 10 minutes on the maintainer's machine, with the gnatprove settings stored in the project file | wall-clock time of the maintainer's run is the reference; CI records its own time for trend only |

## 6.1 Security / privacy

- **Data classification:** public — the library stores no data; it only moves bytes the application gives it.
- **Personal data touched:** none.
- **AuthZ/AuthN impact:** none — the library has no roles or permissions; checking that Listener code respects ownership and touches no global state is left to the Application developer (clarify, 2026-12-12).
- **Abuse cases:**
  - A hostile peer sends an endless stream of data: the library never buffers more than the array the Application developer passes to a read, so memory use stays bounded.
  - A peer resets the connection in the middle of a write: both directions are closed with the Error kind "reset" and resources are released (AC-07).
  - Descriptor exhaustion through many connections: Connect returns the Error kind "resources exhausted" instead of failing in an undefined way.
  - A malformed address text: Connect rejects it with "invalid address" before any attempt (AC-02).
- **Security review:** N/A — no new permission boundary and no personal data; the risky point is the trusted boundary to the operating system, covered by AC-14 and N2.

## 7. Metrics / KPIs

- **Unproved checks in the library** — baseline: not measured (prototype not in SPARK), target: 0 when the first slice is merged into main.
- **Trusted contracts present in the trusted-contract list** — baseline: 0% (prototype lists none), target: 100% when the first slice is merged into main.
- **Acceptance criteria passing** — baseline: 0 of 19, target: 19 of 19 when the first slice is merged into main.
- **Open-descriptor growth after 1000 connect/close cycles** — baseline: not measured (prototype leaks a descriptor on reset), target: 0 when the first slice is merged into main.

## 8. Open questions

None open. Resolved by the owner during specify (2026-12-11), recorded in §1 ¶4: ownership of Listeners and Streams, Stream/Context passing without pointers, Context without formal subprograms, and no re-entrant callbacks (AC-16); the `sparklib` container requirement was dropped by clarify (2026-12-12). Clarify (2026-12-12) resolved 17 ambiguities in place and deferred none: read and write outcomes (AC-04, AC-05), close operations (AC-08a), Connect failures and Listener ownership (AC-02, AC-02b), terminal events (AC-03), event processing (AC-17), Manager shutdown (AC-18), the Error kind set (AC-09), the Silver definition (N1), the address grammar (AC-02), and test and proof-time measurement (AC-04, N3, N4, N6, US-08); AC-12 and the global-variable clause of AC-11 were removed, leaving those checks to the Application developer. Design (2026-12-12) changed AC-02b and AC-03 so that Connect itself returns a connect failure the operating system reports at once, instead of turning it into a later rejected. Design (2026-12-12) relaxed US-02, AC-04, AC-05 and AC-08a: can read and can write come at least once per transition to ready and may also come when nothing is ready, with no upper bound on their number; AC-08a no longer promises input closed right after the callback that called close input: the Listener receives can read instead and ends the input with a read returning zero bytes (ADR-0007). Specify (2026-12-12) resolved OQ-3 of `contracts/public-api.md` by changing AC-08a: close input no longer discards input; everything received until a read returns zero bytes stays readable (recorded in §1 ¶4). The brief's remaining items (trusted modelling of operating-system calls, error/address style) are settled by US-07/AC-14 and US-01/US-04.

Deferred by review (2026-12-12, `_review/review-2026-12-12.md`):

| # | Question | Owner | Due |
|---|---|---|---|
| R-F9 | Event buffers on the stack: each `Process_Events` allocates two Capacity-sized event arrays (`source/network-polls.adb:102`, `source/network-linux.adb:410`), about 28 bytes per slot, so a large Capacity can raise Storage_Error outside the proof (§6.1 memory bounds). Decide: a Manager-owned raw buffer converted in place, or a fixed cap on events per wait. | Max Reznik | next feature after network-spark |
