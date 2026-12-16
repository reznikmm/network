---
status: Draft
owner: "Max Reznik"
reviewers: ["Tech Lead", "Security Lead"]
updated_at: "2026-12-16"
feature_size: "M"
---

# Spec — network-server

> **Glossary:** [Project context](../../../CONTEXT.md) and [server context](./CONTEXT.md)
> **Source:** [Interview brief](../../idea-brief.md), §§2–8.
> **References:** [Manager contract](../../../source/network-generic_managers.ads), [client specification](../network-spark/spec.md) and [client architecture](../network-spark/sad.md#4-solution-strategy).

## 1. Context

An Application developer can open outgoing connections but cannot accept incoming
ones. A server therefore cannot reuse the library's event handling for both ends
of a conversation.

The client milestone is complete. The next experiment is to demonstrate a
working echo server while retaining the same proof standard. There is no external
deadline or downstream compatibility commitment.

One Manager handles both directions. The application supplies a fresh Listener
for each admitted connection. That Listener receives the same events and Stream
as an outgoing connection and follows the same close rules.

Each listening socket occupies one slot in the Manager's shared capacity.
When all slots are occupied, the Manager accepts the incoming connection and
immediately closes it without calling the factory. When capacity is available,
the factory must return a fresh, non-null Listener. Returning null violates
the factory contract.

If the requested address and port are already in use, the listen operation
returns the new Error kind `Address_In_Use` with the operating system error code.
This extends the closed set in the client specification (AC-09).

Once listening starts, the Manager reports failures to the Server_Listener
through `Accept_Failed`, passing an Error and keeping the listening socket
active. The same callback reports slot exhaustion after the Manager closes
the excess connection. The Error kind for slot exhaustion is `Resources_Exhausted`.

The [brief](../../idea-brief.md#5-out-of-scope) records the implementation constraints.
The proof sketch in §6 of the brief covers the allocation callback alone.
Integration with the Manager still needs verification.

## 2. Goals

- Let an Application developer start a server on an explicit numeric IPv4 address and port and handle failures as values.
- Demonstrate a complete exchange and orderly close with both ends managed together, while keeping existing client scenarios passing.
- Demonstrate Silver proof for the extended library and the runnable echo server example in `examples/tcp_echo_server`.

## 3. Non-goals

- Port zero and discovery of an assigned port are deferred because the first example uses a known endpoint.
- Independent shutdown of a listening socket is deferred to keep its lifetime tied to Manager shutdown.
- Application-defined admission policies are excluded to keep connection creation uniform.
- The experiment retains the platform and proof scope of the client milestone and makes no API stability or package publication commitment.

## 4. User stories

### US-01: Start listening for connections

**As a** Application developer
**I want** to start listening on a numeric IPv4 address and port and receive the result immediately
**So that** I can correct a failed start before processing events.

### US-02: Handle each incoming connection

**As a** Application developer
**I want** to create a fresh Listener for each admitted connection
**So that** I can reuse my existing Stream and event handling code.

### US-03: Observe failures during acceptance

**As a** Application developer
**I want** to receive notifications of operating system failures and exhausted capacity
**So that** I can diagnose why connections are being lost while the server keeps listening.

### US-04: Share one Manager across directions

**As a** Application developer
**I want** to drive incoming and outgoing connections through one Manager
**So that** I can exchange data in both directions using one event loop.

### US-05: Shut down the server

**As a** Application developer
**I want** to release listening sockets, connections and their application objects in one shutdown
**So that** I can safely reuse the Manager.

### US-06: Verify the library and example

**As a** Library maintainer
**I want** to verify the library and echo server example at Silver and run the existing client scenarios
**So that** I can check both proof coverage and client behavior before release.

## 5. Acceptance criteria

### AC-01 (US-01) — happy

**Given** an open Manager with free capacity and an available numeric IPv4 address and port
**When** the Application developer calls Listen with a Server_Listener
**Then** Listen succeeds without waiting for a client, the Manager owns the Server_Listener and the caller’s owning reference is cleared.

### AC-02 (US-01) — error

**Given** an address outside the numeric IPv4 and port grammar of client criterion AC-02, including port zero
**When** the Application developer calls Listen
**Then** Listen immediately returns Invalid_Address with operating system code zero.

### AC-03 (US-01) — error

**Given** another socket holds the requested address and port exclusively
**When** the Application developer calls Listen there
**Then** Listen returns Address_In_Use with the operating system error code.

### AC-04 (US-01) — domain invariant

**Given** the caller owns a Server_Listener
**When** Listen fails for any reason, including a full Manager
**Then** the caller retains ownership, no callback runs for that attempt and the attempt leaves no slot or socket allocated.

### AC-05 (US-04) — domain invariant

**Given** an open Manager with two free slots and two available endpoints
**When** the application starts listening on both with separate Server_Listener objects
**Then** both remain active, each consumes one slot and a further Listen on an available endpoint returns Resources_Exhausted.

### AC-06 (US-02) — happy

**Given** a listening socket and a free slot
**When** the Manager accepts a connection
**Then** the corresponding Server_Listener factory receives the remote IPv4 address, remote port and application Context exactly once and must supply a fresh non-null Listener to the Manager.

### AC-07 (US-02) — domain invariant

**Given** a new Listener supplied by the factory
**When** the Manager delivers its first event
**Then** the event is Connected with both directions of the Stream open.

### AC-08 (US-02) — cross-context

**Given** an established incoming connection
**When** the application exchanges data and closes either direction
**Then** the Listener observes the same readiness, byte transfer, half-close and terminal event rules as for an established outgoing connection.

### AC-09 (US-03) — error

**Given** a listening socket and no free slots
**When** the Manager accepts another connection
**Then** it immediately closes that connection without invoking the factory, then calls Accept_Failed with Resources_Exhausted on the corresponding Server_Listener and keeps listening.

### AC-10 (US-03) — error

**Given** an active listening socket
**When** the operating system reports an actual acceptance failure
**Then** the corresponding Server_Listener receives Accept_Failed with the Error and its operating system code, and listening remains active.

### AC-11 (US-04) — cross-context

**Given** a Manager with capacity for a listening socket and both ends of a connection
**When** the application connects to its own listening address through that Manager
**Then** the same event loop delivers events to both Listeners and each can exchange bytes with the other.

### AC-12 (US-04) — domain invariant

**Given** several events are pending across listening sockets and connections
**When** the Manager dispatches callbacks during event processing or shutdown
**Then** each callback returns before the next begins, including factory and failure callbacks.

### AC-13 (US-01) — authorization

**Given** Listen has transferred ownership of a Server_Listener to the Manager
**When** the caller tries to access that object through its previous owning reference
**Then** the cleared reference grants no access to the object while the Manager owns it.

### AC-14 (US-05) — domain invariant

**Given** a Manager owns listening sockets and established connections
**When** the application calls Shutdown
**Then** all sockets close, all owned Listener and Server_Listener objects are released exactly once and the closed Manager can be initialized again.

### AC-15 (US-04) — happy

**Given** the library client and echo server share one Manager on loopback
**When** the client sends a known nonempty byte sequence and finishes sending
**Then** the client receives exactly the same bytes in order and both connections close cleanly.

### AC-16 (US-06) — cross-context

**Given** the library includes server support
**When** the Library maintainer runs all existing client scenarios
**Then** every scenario passes with its original behavioral expectations.

### AC-17 (US-06) — happy

**Given** the extended library and echo server example
**When** the Library maintainer checks both at Silver
**Then** both proof reports show zero unproved runtime checks.

## 6. Non-functional requirements

| Aspect | Target | Measurement |
|---|---|---|
| N1 Silver proof | Zero unproved checks, flow errors or flow warnings in the library and echo server example. No suppressed warnings or proof justifications. | Inspect proof reports for all non-generic units, dedicated proof instantiations of generic units and the example. Review sources and proof settings for suppressions. |
| N2 Trusted boundary | Document 100% of Trusted contracts. Only operating system call bindings may be excluded from SPARK analysis. | Compare the trusted contract list with the bindings and all analysis exclusions. Verify that Manager and polling logic remain in scope. |
| N3 Descriptor lifetime | Zero growth in open descriptors after 1,000 incoming connection and close cycles. | Count process descriptors on loopback with the same listening socket active before the first cycle and after the last connection closes. Include orderly closes and peer resets. |
| N4 Large payload | Echo 16 MiB with zero missing, extra or changed bytes. | Send a deterministic payload over loopback, drain replies while sending and compare the entire response with the original byte sequence. |
| N5 Stability | 100 consecutive successful runs of AC-15. | Repeat the shared Manager loopback scenario and record every outcome. |
| N6 Proof duration | Full library proof completes in at most 10 minutes on the maintainer’s machine. | Measure elapsed wall time with the project proof settings. Report example proof time separately. |
| N7 Capacity recovery | 100 consecutive overload and recovery cycles with no leaked resources or failed recoveries. | Fill all slots, observe AC-09, release a connection and complete a fresh echo exchange without restarting the listener. After each cycle compare descriptor and live Listener counts with the listening-only baseline. |

## 6.1 Security / privacy

- **Data classification:** confidential — payloads may contain sensitive application data. The library does not persist or log payloads or peer addresses.
- **Personal data touched:** the remote IPv4 address and port are potentially identifying connection metadata. The factory receives them for the current connection.
- **AuthZ/AuthN impact:** the application handles authentication and authorization. Accepting a connection gives the peer no application privileges.
- **Abuse cases:**
  - Excess connections cannot cause unbounded allocation of Listeners. The Manager closes each excess connection before reporting exhausted capacity (AC-09).
  - A client reset or other connection-specific failure affects only that connection. The Manager continues serving other clients.
  - Malformed listening addresses are rejected before any operating system call to establish a listening socket (AC-02).
- **Security review:** Required because the server accepts inbound connections and exposes peer metadata to application code.

## 7. Metrics / KPIs

Measure all targets before merging the server feature. The combined server baseline
has not been measured. Record the first integrated run for each metric and compare
it with the final run using the same checks.

| Metric | Baseline measurement | Merge target |
|---|---|---|
| Unproved checks | Count checks in the first N1 reports for the library and echo example. | 0 |
| Trusted contract coverage | Compare the first integrated binding inventory with the documented list (N2). | 100% |
| Acceptance criteria met | Record pass or fail for each criterion on the first integrated build. | 17 of 17 |
| Client regressions | Compare the first integrated client run with the client milestone scenarios (AC-16). | 0 |
| Open descriptor growth | Measure the first 1,000-cycle run (N3). | 0 descriptors |
| Recovery after overload | Count successful recoveries in the first 100-cycle run (N7). | 100 of 100 |

## 8. Open questions

None. The owner resolved the brief’s open questions during specification.
The representation of listening sockets and the detailed state transitions
belong to design.
