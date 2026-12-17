---
status: Draft
owner: "Max Reznik"
reviewers: ["Tech Lead", "Security Lead"]
updated_at: "2026-12-17"
feature_size: "M"
target_surfaces: [library-sdk]
---

# Software Architecture Document — split-stream-listener

## 1. Introduction and goals

An Application developer implements five Stream_Listener callbacks for byte readiness and closure. Three independent interfaces separate server admission, connection diagnostics and stream events. Accepted supplies a fresh Connection_Listener. For both outgoing and accepted connections, Connected supplies a separate Stream_Listener. The Manager retains both objects through Disconnected and releases the stream listener first.

The [specification](spec.md) defines three quality goals.

1. Diagnostic isolation — 0 stale or misattributed causes.
2. Callback serialization — At most 1 active callback per Manager.
3. Silver proof — 0 newly unproved runtime checks in changed units.

| Stakeholder | Interest |
|---|---|
| Application developer | Reuse stream callbacks and retain a copy of the original cause after disconnection. |
| Library maintainer | Enforce connection roles at compile time, migrate consumers and preserve Silver proof. |

## 2. Constraints

**Technical.** The [Alire crate](../../../alire.toml) targets Ada 2022. Preserve SPARK contracts, the limited application-defined Context, and serialized dispatch during Process_Events and Shutdown. The socket can be released before the last directional callback. GNATprove 16.2 stops flow analysis on interface inheritance in this project. Keep the listener interfaces independent and implement Network.Streams.Stream directly on the private connection type.

**Shutdown.** The caller must invoke Shutdown outside callbacks of that Manager. This restriction also covers terminal callbacks during Shutdown. Process_Events returns with an open Manager. Shutdown returns with a closed Manager holding no listeners. The restriction applies to all Ada clients, including callback bodies outside the scope of SPARK analysis.

**Organisational.** The owner accepts source incompatibility. Migrate examples and tests together with the library. Security review covers diagnostic isolation and ownership transfer. The specification sets no calendar deadline.

**Conventions.** Follow [AGENTS.md](../../../AGENTS.md). Keep Network.Connections private. Use values for expected transport errors. Preserve the existing Linux trusted contracts and compare Silver findings with revision `2e71885`.

**Regulatory and external.** Diagnostics are internal and introduce no personal fields. The specification defines no additional regulatory requirements.

## 3. Context and scope

The application drives the Manager and supplies Context and listeners. The library dispatches callbacks in the application process. Linux supplies readiness and socket results, including errors that the transport maps to an Error kind while retaining the original code.

| External system | Into the library | Out of the library |
|---|---|---|
| Host application | Manager calls, Context and listener ownership on successful transfer | Role-specific callbacks and startup results |
| Linux kernel | Socket results, readiness and error codes | Socket operations and polling requests |

```mermaid
C4Context
    title Network library context
    Person(developer, "Application developer", "Implements listeners and drives the Manager")
    Person(maintainer, "Library maintainer", "Maintains and proves the library")
    System_Ext(host, "Host application", "Provides Context and listeners")
    System(network, "Network", "Asynchronous Ada network library")
    System_Ext(linux, "Linux kernel", "Sockets and readiness")
    Rel(developer, host, "Develops")
    Rel(maintainer, network, "Tests and proves")
    Rel(host, network, "Drives the Manager")
    Rel(network, host, "Delivers server, connection and stream events")
    Rel(network, linux, "Performs socket operations and waits for readiness")
```

**Trust boundary.** The Manager controls listener lifetime after transfer. Only the affected Connection_Listener receives directional failure details. A copied diagnostic remains valid after disconnection. The Stream_Listener receives a Boolean flag on each directional closure. Acceptance errors go to the Server_Listener. Network.Linux isolates kernel calls.

## 4. Solution strategy

### Delivery

The sole delivery target is the existing Ada library (`library-sdk`). Applications rebuild against the new listener types. The TCP client and echo server serve as migration examples and build checks under AC-10.

### Independent listener roles

Under ADR-0008 the application shares one Generic_Listeners instance with Generic_Managers under ADR-0004. Generic_Listeners defines the five stream events using Streams and Context. Generic_Managers defines independent server and connection interfaces. Accepted supplies a fresh connection listener. Connected supplies a distinct stream listener for either origin. Connect transfers ownership only on successful startup. Keep both established listeners alive until Disconnected returns, then release the stream listener before the connection listener.

### Directional failures

Under ADR-0007 the private Connection implements Network.Streams.Stream directly. Retain each original failure as a value until dispatch, even after descriptor release. Deliver Input_Failed or Output_Failed to the connection listener and wait for its return before the corresponding stream closure. Only the Boolean flag crosses the stream boundary. Remove Network.TCP.Stream, Last_Error and Current_Error.

### Synchronous shutdown

Under [ADR-0006](adr/0006-keep-shutdown-synchronous-outside-callbacks.md), the application owns the decision to stop. It may set a flag in Context during a callback and check it after Process_Events returns. The Manager finishes ordinary dispatch without interpreting the flag. A subsequent Shutdown cancels pending attempts, completes established connections and releases all resources before returning.

## 5. Building block view

The library remains event-driven. The application and library run in one process. The container boundary below identifies the library distribution. Application code supplies Context, listener implementations and the event loop.

```mermaid
C4Container
    title Network in the host process
    System_Ext(host, "Host application", "Instantiates generics and provides listeners")
    System_Boundary(network, "Network") {
        Container(library, "Network library", "Ada 2022 and SPARK", "Manages TCP connections and delivers serialized callbacks")
    }
    System_Ext(linux, "Linux kernel", "Socket and epoll operations")
    Rel(host, library, "Calls Manager and Stream operations")
    Rel(library, host, "Calls application listeners")
    Rel(library, linux, "Uses Network.Linux bindings")
```

| Boundary | Responsibility |
|---|---|
| Generic_Listeners → Streams | Declare readiness and closure operations using the general Stream and Context. |
| Generic_Managers → Generic_Listeners | Accept the application’s instance and use its stream listener type for the result of Connected. |
| Manager → Connection | Own the typed connection and stream listeners in the same slot under ADR-0008. Dispatch each directional cause under ADR-0007. |
| Connections → Streams | Implement the byte stream directly and retain directional outcomes independently of the descriptor. |
| Connections → Linux and Polls | Handle socket readiness and preserve original error codes. |

The application owns the event loop. It can read a stop flag in its own Context after Process_Events returns. The proof instantiation, examples and tests consume the same library boundary.

## 6. Runtime view

### Outgoing startup and cancellation (US-03, AC-05, AC-06, AC-06a)

```mermaid
sequenceDiagram
    participant A as Application
    participant M as Manager
    participant C as Connection_Listener
    A->>M: Connect with owned listener
    alt Startup error
        M-->>A: Error and unchanged reference, no callback
    else Startup succeeds
        M-->>A: Success and null caller reference
        alt Outgoing connection established
            M->>C: Connected with both directions open
            C-->>M: Fresh non-null Stream_Listener
        else Transport rejects attempt
            M->>C: Rejected with original kind and code
            C-->>M: Return
            M->>M: Release connection listener
        else Application calls Shutdown while pending
            A->>M: Shutdown outside callbacks
            M->>C: Rejected with Other and code 0
            C-->>M: Return
            M->>M: Release connection listener and finish remaining slots
            M-->>A: Closed and empty
        end
    end
```

Each attempt resolves once. Rejected is the sole callback on an unsuccessful transferred attempt. No Stream exists on either rejection path.

### Incoming admission (US-04, AC-07, AC-07a)

```mermaid
sequenceDiagram
    participant M as Manager
    participant S as Server_Listener
    participant C as Connection_Listener
    alt Acceptance or registration fails
        M->>S: Accept_Failed with original kind and code
    else Capacity exhausted
        M->>S: Accept_Failed with capacity error
    else Connection registered
        M->>S: Accepted with peer address, port and Context
        S-->>M: Fresh non-null Connection_Listener
        M->>C: Connected with both directions open
        C-->>M: Fresh non-null Stream_Listener
    end
```

The server keeps listening after either failure. Neither failure creates a listener or emits connection events. On success Accepted and Connected each run once. Accepted connections never receive Rejected.

### Established stream and half-close (US-01, US-02, US-03, US-04, AC-01 through AC-04, AC-08, AC-08a)

Both origins enter this flow after Connected returns. The example shows failed input first. Either direction can end first. A clean direction skips its diagnostic. Each closure flag reflects only that direction.

```mermaid
sequenceDiagram
    participant M as Manager
    participant C as Connection_Listener
    participant S as Stream_Listener
    opt Input ready while open
        M->>S: Can_Read
    end
    M->>C: Input_Failed with original kind and code
    C-->>M: Return
    M->>S: Input_Closed with Error true
    opt Output ready while still open
        M->>S: Can_Write
    end
    opt Output failed
        M->>C: Output_Failed with original kind and code
        C-->>M: Return
    end
    M->>S: Output_Closed with output failure flag
    M->>S: Closed with Context
    S-->>M: Return
    M->>C: Disconnected
    C-->>M: Return
    M->>M: Release stream listener then connection listener
```

Dispatch each directional closure once as soon as it is due. Suppress readiness on a closed direction. The open direction remains usable. Only after both closures does Closed run once, followed by Disconnected once. Both listeners remain alive through the final return.

For a shared failure, deliver the same original kind and code once per direction. For separate failures, use the corresponding retained value even after descriptor release. A copied value survives disconnection. Interleaved healthy connections receive no diagnostic and both closure flags are false. Slot reuse starts with fresh outcomes.

### Application-driven shutdown (US-03, US-04, AC-06a, AC-08b)

```mermaid
sequenceDiagram
    participant A as Application
    participant M as Manager
    participant S as Stream_Listener
    A->>M: Process_Events
    M->>S: Can_Read
    S->>S: Set application stop flag in Context
    S-->>M: Return
    M->>M: Finish ordinary dispatch
    M-->>A: Return with Manager open
    A->>M: Shutdown outside callbacks
    M->>M: Complete outstanding terminal events and release listeners
    M-->>A: Closed and empty
```

The flag is optional application policy. Shutdown may also be called directly between event processing calls. For each established connection, close still-open directions as an ordinary Close would, with false flags and no new diagnostics. Preserve earlier failures. Run only the outstanding steps of the established flow. Cancel pending outgoing attempts as above. Release server registrations and close the poll set before returning.

### Story and acceptance criterion coverage

| Story | Criteria | Flow or verification |
|---|---|---|
| US-01 | AC-01 | Established stream and half-close shows the five stream callbacks. §10 checks that a protocol can implement them independently. |
| US-02 | AC-02 | Established stream and half-close shows the diagnostic returning before the matching closure. Either direction can fail first. |
| US-02 | AC-03, AC-04 | The notes below that diagram cover shared and separate causes, copied errors and isolation between connections. |
| US-03 | AC-05, AC-06 | Outgoing startup and cancellation distinguishes retained ownership on startup error from transfer followed by success or rejection. |
| US-03 | AC-06a | Application-driven shutdown triggers the pending cancellation branch in Outgoing startup and cancellation. |
| US-04 | AC-07, AC-07a | Incoming admission shows successful registration and the acceptance, registration and capacity failure branches. |
| US-03, US-04 | AC-08, AC-08a | Established stream and half-close shows readiness on the remaining open direction, final callbacks and listener release order. |
| US-03, US-04 | AC-08b | Application-driven shutdown completes outstanding closures and preserves prior failures for both connection origins. |
| US-05 | AC-09 | Compile-time only. §10 checks required callbacks and rejects misplaced listener types. |
| US-05 | AC-10 | The migrated client and server use outgoing startup, incoming admission and the shared stream flow. §§7 and 10 cover builds and tests. The public API exclusions are static checks. |

## 7. Deployment view

Rebuild the library and its Linux consumers together. Share the listener instance, migrate both factories, move diagnostic handling to connection listeners and remove TCP query dependencies. Update the README, examples, tests and proof instantiation in the same release. No compatibility adapter, service rollout or data migration is involved. Rollback requires matching application and library revisions.

US-05 (AC-09, AC-10) is verified at build and test time under §10. No additional runtime actor is needed.

## 8. Crosscutting concepts

| Concept | Rule |
|---|---|
| Ownership | Transfer only after successful registration. Store distinct typed owners and release them after terminal return in the order defined in §6. |
| Isolation | Consume each pending directional cause once. Keep it independent of descriptor lifetime and clear slot state before reuse. |
| Error reporting | Check Is_Error before reading Value. Preserve the original kind and code without another kernel query. |
| Serialization | Dispatch one callback at a time per Manager. Callbacks return normally and must never invoke Shutdown on their dispatching Manager. |
| Security | Review listener identity, ownership transfer, diagnostic isolation and slot reuse. Keep peer address and port confined to the existing admission boundary. |
| Proof | Preserve readiness and closure preconditions, Global contracts, the private connection data predicate and the Linux trusted contracts. |

## 9. Architecture decisions

Superseded records remain at their original paths for historical references. Only accepted decisions govern the target architecture.

| # | Title | Status | Section |
|---|---|---|---|
| 0001 | [Expose TCP diagnostics through both stream views](adr/0001-expose-tcp-diagnostics-through-both-stream-views.md) | Superseded by 0007 | §4 |
| 0002 | [Define connection listeners in Generic_Managers](adr/0002-define-connection-listeners-in-generic-managers.md) | Superseded by 0008 | §4 |
| 0003 | [Scope Current_Error to directional callbacks](adr/0003-scope-current-error-to-directional-callbacks.md) | Superseded by 0007 | §4 |
| 0004 | [Pass the listener instance to managers](adr/0004-pass-the-listener-instance-to-managers.md) | Accepted | §4 |
| 0005 | [Retain typed ownership in manager slots](adr/0005-retain-typed-ownership-in-manager-slots.md) | Superseded by 0008 | §4 |
| 0006 | [Keep Shutdown synchronous outside callbacks](adr/0006-keep-shutdown-synchronous-outside-callbacks.md) | Accepted | §4 |
| 0007 | [Deliver directional failures to connection listeners](adr/0007-deliver-directional-failures-to-connection-listeners.md) | Accepted | §4 |
| 0008 | [Separate listener interfaces and own two objects per connection](adr/0008-separate-listener-interfaces-and-own-two-objects-per-connection.md) | Accepted | §4 |

## 10. Quality requirements

| When | Then (specification §6) | How to verify |
|---|---|---|
| Directions end independently in either order or share a failure | 0 stale or misattributed causes | Compare flags, kind and code for AC-02 through AC-04. Trace failure return before matching closure, including after descriptor release. Check copies after Disconnected, two interleaved listeners and clean slot reuse. |
| Process_Events and Shutdown handle multiple connections | At most 1 active callback per Manager | Count entries and exits per Manager in Context, record peak depth and check the terminal trace including cancellation. |
| The Library maintainer proves changed units at Silver | 0 newly unproved runtime checks in changed units | Compare individual GNATprove findings with revision 2e71885 using identical toolchain, project switches and proof settings. Map relocated declarations and include Network.Proof_Instantiation. |

For specification §7, compile a protocol implementing only the five stream callbacks with no transport error parameters. Compile a minimal implementation of each independent interface. Omit each of the twelve required callbacks in separate negative cases. Reject a stream-only argument to Connect or result of Accepted and a connection-only result of Connected. Confirm the expected diagnostic in each case. Inventory consumers at 2e71885, build both examples and run `alr -C testsuite/ run` after `alr build`. Verify all affected consumers migrated.

## 11. Risks and technical debt

The Library maintainer verifies these mitigations before merge. The [review](_review/review-2026-12-17.md) remains open for implementation and verification.

| Risk | Severity | Mitigation | Owner |
|---|---|---|---|
| Calling Shutdown from an active callback releases its listener prematurely | High | Document the caller restriction for all Ada clients. Exercise an application stop flag followed by synchronous Shutdown after Process_Events returns. | Library maintainer |
| An established listener is freed before Disconnected returns or released twice | High | Trace object identities and finalization order for both origins, including shutdown after half-close. | Library maintainer |
| Descriptor release or slot reuse misattributes a diagnostic | High | Record both directions per listener across interleaved healthy and failing connections, then reuse the slot. | Library maintainer |
| Changes to generic interfaces or ownership prevent Silver verification | High | Run the proof instantiation and compare findings against 2e71885 under §10. Incomplete analysis blocks release. | Library maintainer |
| Separate Generic_Listeners instances produce incompatible types | Medium | Share the instance between the protocol and its managers. Compile both examples and the proof client. | Library maintainer |

No architectural questions were deferred.

## 12. Glossary

The [project glossary](../../../CONTEXT.md) and [feature glossary](CONTEXT.md) define the domain terms. The feature definitions take precedence.

| Term | Meaning |
|---|---|
| Context | Application-defined state passed through Manager operations and callbacks. |
| Manager | Owns transferred listeners and connections, waits for readiness and dispatches events. |
| Stream | A bidirectional byte connection to a remote peer. |
| Server_Listener | Independent listener for Accepted and Accept_Failed on a listening server. |
| Connection_Listener | Independent listener for Connected, Rejected, Input_Failed, Output_Failed and Disconnected on one attempt or accepted connection. |
| Stream_Listener | Independent listener for Can_Read, Can_Write, Input_Closed, Output_Closed and Closed. Only directional closures carry Boolean error flags. |
| Silver | SPARK proof of absence of runtime errors. |
