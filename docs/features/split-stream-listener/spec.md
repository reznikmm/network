---
status: Draft
owner: "Max Reznik"
reviewers: ["Tech Lead", "Security Lead"]
updated_at: "2026-12-17"
feature_size: "M"
---

# Spec — split-stream-listener

> [Idea brief](../../idea-brief.md) §§1–8 · [Project glossary](../../../CONTEXT.md) · [Feature glossary](CONTEXT.md)

## 1. Context

At revision 2e71885, a protocol using an established Stream had to implement seven callbacks and accept transport diagnostics. Protocol authors need only byte readiness and closure events.

The revised public contract supersedes the inheritance and diagnostic lookup decisions in the idea brief and resolves its §8 question. Server_Listener, Connection_Listener and Stream_Listener are independent interfaces. None inherits from another.

Accepted returns a Connection_Listener. Connected returns a Stream_Listener for either an outgoing or an accepted connection. The Manager keeps both objects alive through connection termination. The Connection_Listener receives transport diagnostics directly, even when the socket has already been released. This removes the need for Network.TCP.Last_Error and Current_Error.

Shutdown cancels a pending outgoing attempt with Error kind Other and operating-system code 0.

## 2. Goals

- Let a protocol implement only the five stream events.
- Deliver the original cause to the correct connection and a Boolean flag to the corresponding stream direction.
- Make ownership and terminal events explicit for successful, rejected and cancelled attempts.
- Migrate existing clients, servers, examples and tests.

## 3. Non-goals

- Adding standalone Failed or Stopped callbacks.
- Implementing new protocol layers, compatibility adapters or a diagnostic history.

## 4. User stories

### US-01: Reuse stream events

**As an** Application developer
**I want** to implement a Stream_Listener with only readiness and closure events
**So that** a protocol can process bytes without transport dependencies.

### US-02: Diagnose a failed direction

**As an** Application developer
**I want** to receive and copy the original transport error in Input_Failed or Output_Failed
**So that** I can diagnose the correct direction after the callback returns.

### US-03: Connect an outgoing client

**As an** Application developer
**I want** to supply a Connection_Listener for an outgoing attempt
**So that** I can track ownership and distinguish startup failure, rejection and success.

### US-04: Accept an incoming connection

**As an** Application developer
**I want** my Server_Listener to return a fresh Connection_Listener from Accepted and report acceptance errors through Accept_Failed
**So that** I can handle each incoming connection independently and keep listening after an acceptance error.

### US-05: Migrate examples and tests

**As a** Library maintainer
**I want** examples and tests to exercise the new listener requirements
**So that** consumers can migrate and detect an incomplete or misplaced listener before execution.

## 5. Acceptance criteria

### AC-01 (US-01) — happy path

**Given** an Application developer extending Stream_Listener with protocol events
**When** the developer implements Can_Read, Can_Write, Input_Closed, Output_Closed and Closed
**Then** the protocol needs no connection callbacks or transport error types. Only Input_Closed and Output_Closed take a Boolean Error flag. Closed still receives only the listener and Context.

### AC-02 (US-02) — error

**Given** one direction fails and the other closes cleanly, in either order
**When** the Manager reports the two outcomes
**Then** only the failed direction produces a diagnostic, exactly once through Input_Failed for input or Output_Failed for output. The Connection_Listener receives the original Error kind and operating-system code even after socket release. A copy remains valid after disconnection. Only the failed direction's closure carries Error set to true.

For every failure, including those in AC-03, Input_Failed returns before Input_Closed for failed input, and Output_Failed returns before Output_Closed for failed output. This rule imposes no order between directions.

### AC-03 (US-02) — shared failure

**Given** both directions are open
**When** one transport failure ends both
**Then** Input_Failed and Output_Failed each deliver the same original kind and code exactly once. Input_Closed and Output_Closed each carry Error set to true. If separate failures end the directions, each diagnostic carries its own cause.

### AC-04 (US-02) — authorization

**Given** two established connections with distinct listeners
**When** one connection fails while the other closes cleanly
**Then** only the affected Connection_Listener receives the failure details. Neither Stream_Listener receives a transport error. Both flags on the healthy connection are false.

### AC-05 (US-03) — error

**Given** a client supplies a Connection_Listener
**When** Connect returns a startup error
**Then** the client retains ownership of the same Connection_Listener, its reference remains unchanged and no callback occurs for this attempt.

### AC-06 (US-03) — happy path

**Given** Connect returns without an error, transferring ownership of the outgoing Connection_Listener to the Manager and setting the caller’s reference to null
**When** the attempt resolves
**Then** success delivers Connected exactly once with both directions open. Connected returns a fresh non-null Stream_Listener to the Manager before any stream event. Failure delivers only Rejected exactly once with the full transport error and no Stream. The Manager releases the Connection_Listener after Rejected returns.

### AC-06a (US-03) — shutdown during connection setup

**Given** the Manager owns an outgoing Connection_Listener whose attempt is still pending
**When** the Manager begins processing Shutdown and the attempt is still pending
**Then** the Manager delivers Rejected exactly once with the cancellation diagnostic defined in §1 and no Stream. It delivers no other event to that listener and releases it after Rejected returns.

Outside a callback of the same Manager, Shutdown completes before it returns. Inside such a callback, Shutdown records the request and returns without dispatching events. After the callback returns, the Manager delivers all remaining ordinary events in the current epoll batch, including the final Drain. It processes Shutdown after that Drain and before Process_Events returns, without waiting for another batch.

Attempts that resolve during the batch follow AC-06. Shutdown rejects only attempts still pending at the batch boundary. Established connections follow AC-08b. Shutdown completes only after all required callbacks have returned and the Manager has released the affected listeners.

### AC-07 (US-04) — cross-context

**Given** a server accepts a connection with capacity available
**When** the Manager calls Accepted once with the peer address, port and Context
**Then** Accepted returns a fresh non-null Connection_Listener to the Manager. Its first event is Connected, exactly once with both directions open. Connected returns a fresh non-null Stream_Listener before any stream event. The accepted connection never receives Rejected.

### AC-07a (US-04) — error

**Given** an active server
**When** acceptance fails or connection capacity is exhausted
**Then** the Server_Listener receives Accept_Failed with the transport error and code or the capacity error, respectively. No Accepted or connection event occurs for that attempt. The server keeps listening.

### AC-08 (US-03, US-04) — domain invariant

**Given** Connected has returned a Stream_Listener for an outgoing or accepted connection
**When** both directions finish
**Then** each direction receives its closure event once. Closed follows both exactly once as the last stream event. After Closed returns, the Manager calls Disconnected exactly once as the last connection event. The Manager retains both listeners until Disconnected returns, then releases the Stream_Listener first and the Connection_Listener second, each exactly once.

### AC-08a (US-03, US-04) — half-close

**Given** a connected Stream with both directions open
**When** one direction finishes while the other remains open
**Then** the Manager delivers that direction's closure event without waiting for the other direction to finish. No Can_Read follows Input_Closed and no Can_Write follows Output_Closed. The open direction remains usable and eligible for readiness events. Neither Closed nor Disconnected occurs until both directions have closed.

### AC-08b (US-03, US-04) — shutdown of established connections

**Given** an established outgoing or accepted connection
**When** the Manager processes a Shutdown request, including one deferred under AC-06a
**Then** the Manager closes each still-open direction as for an ordinary Close, with Error set to false and no new diagnostic. Previously recorded failures retain their original diagnostics and flags. The Manager delivers any remaining events under AC-02, AC-03 and AC-08 without repeating events already delivered. Shutdown completes only after both listeners have been released.

### AC-09 (US-05) — authorization

**Given** three independent interfaces with no inheritance between them
**When** the Library maintainer compiles a minimal implementation of each
**Then** Server_Listener requires only Accepted and Accept_Failed. Connection_Listener requires only Connected, Rejected, Input_Failed, Output_Failed and Disconnected. Stream_Listener requires only the five callbacks in AC-01. Omitting any required callback prevents a concrete implementation from compiling. A stream-only listener cannot satisfy Connect or the result of Accepted, and a connection-only listener cannot satisfy the result of Connected.

### AC-10 (US-05) — happy path

**Given** clients and servers migrated to the three interfaces
**When** the Library maintainer builds examples and runs tests
**Then** examples build and tests pass without adapters. The transport exposes neither Last_Error nor Current_Error. No standalone Failed or Stopped callback is added.

## 6. Non-functional requirements

| Aspect | Target | Measurement |
|---|---|---|
| Diagnostic isolation | 0 stale or misattributed causes | Compare each flag, kind and code against the expected event in AC-02 through AC-04, including the last direction after socket release. |
| Callback serialization | At most 1 active callback per Manager | Record peak callback depth across event processing and shutdown with multiple connections. |
| SPARK Silver proof | 0 newly unproved runtime checks in changed units | Compare individual findings against revision 2e71885 under identical proof settings, accounting for moved declarations. |

## 6.1 Security / privacy

- **Classification** — Internal. Transport failures describe connection state within the application.
- **Personal data** — No new personal fields. Accepted continues to receive the peer address and port.
- **Access** — Only the designated Connection_Listener receives directional diagnostics. The Server_Listener receives acceptance errors.
- **Misuse** — Verify that interleaved connections cannot exchange causes and a clean closure never inherits a previous failure.
- **Security review** — Required for size M. Review diagnostic isolation and ownership transfer.

## 7. Metrics / KPIs

| Metric | Baseline at 2e71885 | Target by merge | Evidence |
|---|---|---|---|
| Mandatory callbacks for protocol reuse | 7 | 5 | Compile a minimal protocol extension against the public interface. |
| Transport error parameters among the five stream events | 2 | 0 | Inspect the public callback declarations and compile the extension without transport diagnostics. |
| Migration of affected examples and tests | 0% use the new interface | 100% | Inventory consumers of the old types and closure signatures at baseline. Build all affected examples and run all affected tests against the replacement interface. |

## 8. Open questions

None.
