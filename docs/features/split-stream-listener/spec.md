---
status: Draft
owner: "Max Reznik"
reviewers: ["Tech Lead", "Security Lead"]
updated_at: "2026-12-16"
feature_size: "M"
---

# Spec — split-stream-listener

> [Idea brief](../../idea-brief.md) §§1–8 · [Project glossary](../../../CONTEXT.md) · [Feature glossary](CONTEXT.md)
> Sources checked at 2e71885 under `source/` include `network-generic_managers.ads`, its body, `network-connections.ads`, its body, `network-streams.ads` and `network-errors.ads`.

## 1. Context

An Application developer implementing a protocol over an established Stream must currently supply all seven Listener callbacks. Even a protocol that only handles bytes and closure must handle connection setup events and accept transport-specific error details.

The owner wants to reuse the stream events in future protocol layers. The current Manager also relies on connection callbacks for outgoing attempts and accepted connections. The two directions can end for different reasons, and the socket can be released before the final direction's callback runs.

Separate the five stream events from the two connection events. Keep detailed diagnostics on each concrete transport stream. The owner accepts a source-breaking migration for clients and server factories (brief §7). The public way to access diagnostics through a general Stream remains a design question (brief §8).

The owner subsequently confirmed that Last_Error on the current transport returns Optional_Error without an event precondition. It reports No_Error outside a failed direction’s closure callback whenever the Stream can validly be queried. Future transports retain their own diagnostic types.

The current transport represents cancellation of a pending outgoing attempt by Shutdown with Error kind Other and operating-system code 0.

## 2. Goals

- Let a protocol reuse stream events without implementing connection setup or depending on transport error types.
- Preserve the cause of each failed direction throughout its callback, including after socket release.
- Migrate clients and server factories while preserving ownership, event order and terminal outcomes.

## 3. Non-goals

- Implementing new protocol layers falls outside this change because they only illustrate reuse.
- Compatibility adapters are excluded because the owner accepted source incompatibility.
- Keeping a history of failures would extend the agreed diagnostic lifetime. Applications can copy details during the callback.

## 4. User stories

### US-01: Reuse stream events

**As an** Application developer
**I want** to implement a Stream_Listener with only readiness and closure events
**So that** a protocol can extend it without transport dependencies.

### US-02: Inspect a failed direction

**As an** Application developer
**I want** to inspect and copy the current transport failure
**So that** I can diagnose the correct direction after the callback returns.

### US-03: Connect an outgoing client

**As an** Application developer
**I want** to supply a Connection_Listener for an outgoing attempt
**So that** I can track ownership and distinguish startup failure, rejection and success.

### US-04: Accept an incoming connection

**As an** Application developer
**I want** my server factory to supply a fresh Connection_Listener
**So that** I can initialize each accepted connection before processing stream events.

### US-05: Migrate examples and tests

**As a** Library maintainer
**I want** examples and tests to exercise the new listener requirements
**So that** consumers can migrate and detect an incomplete connection handler before execution.

## 5. Acceptance criteria

### AC-01 (US-01) — happy path

**Given** an Application developer extending Stream_Listener with protocol events
**When** the developer implements Can_Read, Can_Write, Input_Closed, Output_Closed and Closed
**Then** the protocol needs no connection callbacks or transport error types. Only Input_Closed and Output_Closed take a Boolean Error flag. Closed still receives only the listener and Context.

### AC-02 (US-02) — error

**Given** either direction fails and the other closes cleanly, in either order
**When** the Application developer observes each closure
**Then** Error is true only for the failed direction. Throughout that callback, repeated Last_Error queries return the original Error kind and code even if the socket has been released. A copy taken during that callback retains both values after the callback returns and after both directions have closed. The clean callback reports No_Error.

### AC-03 (US-02) — shared failure

**Given** both directions of a Stream are open
**When** a single transport failure closes both directions
**Then** Input_Closed and Output_Closed each receive Error set to true. Throughout each callback, Last_Error reports the same original Error kind and operating-system code.

### AC-04 (US-02) — authorization

**Given** a failure belongs to one Stream and one direction
**When** an Application developer queries Last_Error on another healthy Stream or makes any valid query outside the queried Stream's failed closure callback
**Then** the result is No_Error. The query requires no event precondition and reveals no pending or previous cause.

### AC-05 (US-03) — error

**Given** a client supplies a Connection_Listener
**When** the attempt fails immediately
**Then** the client retains ownership, receives the startup error and receives no callback.

### AC-06 (US-03) — happy path

**Given** the Manager takes ownership of an outgoing Connection_Listener
**When** the attempt resolves
**Then** the first event is Connected with both directions open on success, or Rejected with the full transport error on failure. Rejected receives no Stream and ends delivery before the Manager releases the listener.

### AC-06a (US-03) — shutdown during connection setup

**Given** the Manager owns an outgoing Connection_Listener whose attempt is still pending
**When** the Application developer calls Shutdown
**Then** the Manager delivers Rejected exactly once with the cancellation diagnostic defined in §1 and no Stream. It delivers no other event to that listener and releases it after Rejected returns, before Shutdown returns.

### AC-07 (US-04) — cross-context

**Given** a server accepts a connection
**When** its factory transfers a fresh Connection_Listener to the Manager
**Then** Connected is the first event for that listener, with both directions open.

### AC-08 (US-03, US-04) — domain invariant

**Given** an outgoing or accepted connection has received Connected
**When** both directions finish
**Then** each direction receives its closure event once. Closed follows both exactly once as the final event, before the Manager releases the listener.

### AC-08a (US-03, US-04) — half-close

**Given** a connected Stream with both directions open
**When** one direction finishes while the other remains open
**Then** the Manager delivers that direction's closure event without waiting for the other direction to finish. No Can_Read follows Input_Closed and no Can_Write follows Output_Closed. The open direction remains usable and eligible for readiness events. Closed follows only after both closure events.

### AC-09 (US-05) — authorization

**Given** a Stream_Listener without the connection role
**When** an Application developer supplies it for an outgoing connection or returns it from a server factory
**Then** both uses fail at compile time because the connection role is required. A Connection_Listener qualifies for both uses. Connected and Rejected are both abstract. A concrete listener that lacks an implementation of either callback fails to compile, even when used only for accepted connections.

### AC-10 (US-05) — happy path

**Given** the replacement of Listener and Listener_Access by Connection_Listener and Connection_Listener_Access
**When** the Library maintainer builds the migrated examples and runs the tests
**Then** the examples build and the tests pass without a compatibility adapter.

## 6. Non-functional requirements

| Aspect | Target | Measurement |
|---|---|---|
| Diagnostic isolation | 0 stale or misattributed causes | Compare each flag, kind and code against the expected event in AC-02 through AC-04, including the last direction after socket release. |
| Callback serialization | At most 1 active callback per Manager | Record peak callback depth across event processing and shutdown with multiple connections. |
| Silver proof | 0 newly unproved runtime checks in changed units | Compare individual findings against revision 2e71885 under identical proof settings, accounting for moved declarations. |

## 6.1 Security / privacy

- **Classification** — Internal. Transport failures describe connection state within the application.
- **Personal data** — No new personal fields.
- **Access** — No identity changes. Connection handling requires a Connection_Listener. A diagnostic query is scoped to the stream and current callback.
- **Misuse** — A query on a healthy peer stream exposes no other stream's failure. A late query reveals no prior failure. A clean closure never inherits a previous failure. A stream-only handler cannot take responsibility for connection setup.
- **Security review** — Required for size M. Review diagnostic isolation and ownership transfer.

## 7. Metrics / KPIs

| Metric | Baseline at 2e71885 | Target by merge | Evidence |
|---|---|---|---|
| Mandatory callbacks for protocol reuse | 7 | 5 | Compile a minimal protocol extension against the public interface. |
| Transport error parameters among the five stream events | 2 | 0 | Inspect the public callback declarations and compile the extension without transport diagnostics. |
| Migration of affected examples and tests | 0% use the new interface | 100% | Inventory consumers of the old types and closure signatures at baseline. Build all affected examples and run all affected tests against the replacement interface. |

## 8. Open questions

- [ ] How can application code receiving `Stream'Class` access the concrete transport's Last_Error safely through public declarations? Keep diagnostics off the common Stream and keep the private connection implementation hidden. Demonstrate both directions from client callbacks, including after socket release. — owner: Library maintainer, due: before design approval.
