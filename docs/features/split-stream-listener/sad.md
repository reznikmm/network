---
status: Draft
owner: "Max Reznik"
reviewers: ["Tech Lead", "Security Lead"]
updated_at: "2026-12-16"
feature_size: "M"
target_surfaces: [library-sdk]
---

# Software Architecture Document — split-stream-listener

## 1. Introduction and goals

An Application developer can reuse five Stream_Listener callbacks without implementing connection setup or importing transport diagnostics. Outgoing clients and server factories supply a Connection_Listener. Migration preserves ownership transfers, callback order and terminal outcomes.

The [specification](spec.md) defines three quality goals.

1. Diagnostic isolation — 0 stale or misattributed causes.
2. Callback serialization — At most 1 active callback per Manager.
3. Silver proof — 0 newly unproved runtime checks in changed units.

| Stakeholder | Interest |
|---|---|
| Application developer | Reuse stream callbacks and copy the correct failure before returning. |
| Library maintainer | Enforce connection roles at compile time, migrate consumers and preserve Silver proof. |

## 2. Constraints

**Technical.** The [Alire crate](../../../alire.toml) targets Ada 2022. Preserve SPARK contracts, the limited application-defined Context, and serialized dispatch during Process_Events and Shutdown. The socket can be released before the last directional callback.

**Organisational.** The owner accepts source incompatibility. Migrate examples and tests together with the library. Security review covers diagnostic isolation and ownership transfer. The specification sets no calendar deadline.

**Conventions.** Follow [AGENTS.md](../../../AGENTS.md). Keep Network.Connections private. Use values for expected transport errors. Preserve the existing Linux trusted contracts and compare Silver findings with revision `2e71885`.

**Regulatory and external.** Diagnostics are internal and introduce no personal fields. The specification defines no additional regulatory requirements.

## 3. Context and scope

The application drives the Manager and supplies Context and listeners. The library dispatches callbacks in the application process. Linux supplies readiness and socket results, including errors that the transport maps to an Error kind while retaining the original code.

| External system | Into the library | Out of the library |
|---|---|---|
| Host application | Manager calls, Context and listener ownership on successful transfer | Callbacks, startup results and diagnostic values |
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
    Rel(network, host, "Dispatches listener callbacks")
    Rel(network, linux, "Performs socket operations and waits for readiness")
```

**Trust boundary.** The Manager controls listener lifetime after transfer. Application code may copy diagnostics during a failed closure. A valid query outside that callback must reveal no pending or previous cause. Kernel calls remain behind Network.Linux.

## 4. Solution strategy

### Delivery

Ship the change in the existing Ada library (`library-sdk`). Applications rebuild against the new listener types.

### Transport diagnostics

[ADR-0001](adr/0001-expose-tcp-diagnostics-through-both-stream-views.md) resolves the public access question in specification §8. Use `Network.TCP.Last_Error (Stream)` on the general callback parameter and `Stream.Last_Error` on a TCP class-wide view. Both return Optional_Error by value. The guarded wrapper returns No_Error for unrelated transports.

### Listener roles and Context

[ADR-0002](adr/0002-define-connection-listeners-in-generic-managers.md) isolates the five stream primitives in Network.Generic_Listeners. Network.Generic_Managers derives Connection_Listener from Listeners.Stream_Listener and adds abstract Connected and Rejected. A protocol can extend the stream interface without depending on Network.Errors.

[ADR-0004](adr/0004-pass-the-listener-instance-to-managers.md) passes the application’s listener instance into Generic_Managers. The formal package supplies Listeners.Context and the exact stream type used by the protocol.

### Callback lifetime

[ADR-0003](adr/0003-scope-current-error-to-directional-callbacks.md) adds Current_Error to each Connection_Data. Deliver publishes the Optional_Error returned by Take_Event through private connection operations, passes its discriminant as the closure flag and clears the snapshot on return. The pending directional causes remain independent.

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

```text
source/
  network-streams.ads             Common byte stream interface
  network-generic_listeners.ads   New stream role and Context formal
  network-generic_managers.*      Connection and server roles, slots and dispatch
  network-tcp.*                   New public TCP interface and guarded query
  network-connections.*           Private TCP implementation and per-stream state
  network-errors.ads              Existing value types
  network-proof_instantiation.ads Shared instance for proof
examples/
  tcp_client/
  tcp_echo_server/
testsuite/src/                    Runtime scenarios and proof clients
```

| Boundary | Responsibility |
|---|---|
| Generic_Listeners → Streams | Define readiness and closure contracts using only the general Stream and Context. |
| Generic_Managers → Generic_Listeners | Derive the connection role and require Connection_Listener_Access at Connect and Create_Listener. |
| Manager → Connection | Keep a non-null typed listener in each occupied connection slot under [ADR-0005](adr/0005-retain-typed-ownership-in-manager-slots.md). Deliver takes one event at a time. |
| Connections → TCP → Streams | The private Connection implements TCP.Stream. The public wrapper dispatches through that interface without naming the private child. |
| Connections → Linux and Polls | Preserve socket handling, error mapping and polling. No diagnostic query calls the kernel. |

## 6. Runtime view

### Stream readiness and half-close

The client implements the five Stream_Listener callbacks. The service delivers them one at a time. Only the two directional closures carry a Boolean Error flag. This example shows two clean closures.

```mermaid
sequenceDiagram
    participant S as Service
    participant C as Client
    Note over S,C: Connected has returned with both directions open
    loop While both directions remain open and readiness is due
        alt Input ready
            S->>C: Deliver Can_Read
        else Output ready
            S->>C: Deliver Can_Write
        end
        C-->>S: Return
    end
    alt Input ends first
        S->>C: Deliver Input_Closed with False immediately
        C-->>S: Return
        Note over S,C: Suppress Can_Read and keep output usable
        loop Whenever output is ready until it ends
            S->>C: Deliver Can_Write
            C-->>S: Return
        end
        S->>C: Deliver Output_Closed with False
    else Output ends first
        S->>C: Deliver Output_Closed with False immediately
        C-->>S: Return
        Note over S,C: Suppress Can_Write and keep input usable
        loop Whenever input is ready until it ends
            S->>C: Deliver Can_Read
            C-->>S: Return
        end
        S->>C: Deliver Input_Closed with False
    end
    C-->>S: Return
    S->>C: Deliver Closed once with only the listener and Context
    C-->>S: Return
    S->>S: Release listener
    Note over S,C: Each direction closed once and delivery has ended
```

### Failed direction before clean closure

The client copies the failure into Context while the failed direction’s callback is active. The other direction remains usable until it closes cleanly.

```mermaid
sequenceDiagram
    participant S as Service
    participant C as Client
    Note over S,C: Both directions are open and only one fails
    S->>S: Publish the failed direction’s original cause
    alt Input fails first
        S->>C: Deliver Input_Closed with True
    else Output fails first
        S->>C: Deliver Output_Closed with True
    end
    loop Each query during the failed closure
        C->>S: Query Last_Error on this stream
        S-->>C: Return the original kind and code
    end
    C->>C: Copy the error into Context
    C-->>S: Return
    S->>S: Clear Current_Error
    Note over S,C: The copy retains both values while the other direction stays open
    alt Output ends cleanly after input failed
        S->>C: Deliver Output_Closed with False
    else Input ends cleanly after output failed
        S->>C: Deliver Input_Closed with False
    end
    C->>S: Query Last_Error on this stream
    S-->>C: Return No_Error
    C-->>S: Return
    S->>C: Deliver Closed with Context
    C-->>S: Return
    S->>S: Release listener
    Note over S,C: Context still holds the original kind and code
```

### Shared failure and diagnostic isolation

One failure ends both directions of stream A. Stream B remains healthy. The service delivers Input_Closed and Output_Closed once each, in whichever order they become due.

```mermaid
sequenceDiagram
    participant S as Service
    participant C as Client
    Note over S,C: Both directions of A are open and B is healthy
    S->>S: Record the same cause for both directions of A
    loop Once per direction of A
        opt Valid query before delivery
            C->>S: Query Last_Error on A
            S-->>C: Return No_Error
        end
        S->>S: Publish the original cause on A
        alt Delivering input closure
            S->>C: Deliver Input_Closed on A with True
        else Delivering output closure
            S->>C: Deliver Output_Closed on A with True
        end
        loop Each query during this callback
            alt Query the affected stream
                C->>S: Query Last_Error on A
                S-->>C: Return the same original kind and operating-system code
            else Query the healthy stream
                C->>S: Query Last_Error on B
                S-->>C: Return No_Error
            end
        end
        C-->>S: Return
        S->>S: Clear Current_Error on A
    end
    S->>C: Deliver Closed with Context
    C-->>S: Return
    S->>S: Release the listener for A
    Note over S,C: No valid query exposes a pending or previous cause
```

### Outgoing startup and cancellation

```mermaid
sequenceDiagram
    participant App as Host application
    participant M as Manager
    participant L as Connection_Listener
    App->>M: Connect with owning access value
    alt Immediate failure
        M-->>App: Startup error and unchanged ownership
    else Ownership transferred
        M-->>App: No_Error and null caller access
        alt Shutdown while pending
            App->>M: Shutdown
            M->>L: Rejected with Other and code 0
            L-->>M: Return
            M->>M: Release listener
            M-->>App: Return after shutdown
        else Asynchronous failure
            M->>L: Rejected with original Error
            L-->>M: Return
            M->>M: Release listener
        else Established
            M->>L: Connected with both directions open
            L-->>M: Return
        end
    end
```

Immediate failure schedules no callback. Both rejection branches deliver exactly one event without a Stream. For an accepted socket, Server_Listener.Create_Listener transfers a fresh non-null listener. Its first event is Connected with both directions open. Both establishment paths continue with the same dispatch loop.

### Final failed output after clean input

```mermaid
sequenceDiagram
    participant M as Manager
    participant C as Connection
    participant L as Connection_Listener
    M->>C: Take_Event for clean input
    C-->>M: Input_Closed and No_Error
    M->>C: Publish No_Error
    M->>L: Input_Closed with False
    L->>C: Last_Error through TCP wrapper
    C-->>L: No_Error
    L-->>M: Return
    M->>C: Clear Current_Error
    Note over M,C: Output remains usable until it ends
    M->>C: Take_Event for failed output
    C->>C: Copy Output_End then release descriptor
    C-->>M: Output_Closed and failure
    M->>C: Publish the copied failure
    M->>L: Output_Closed with True
    loop Each query inside the callback
        L->>C: Last_Error through TCP wrapper
        C-->>L: Same original kind and code
    end
    L->>L: Save value in Context
    L-->>M: Return
    M->>C: Clear Current_Error
    M->>C: Take_Event
    C-->>M: Closed
    M->>L: Closed with Context
    L-->>M: Return
    M->>M: Release listener
```

Deliver each direction’s closure once as soon as due. Suppress Can_Read after Input_Closed and Can_Write after Output_Closed. The opposite open direction remains eligible for readiness. Reverse the directions for failed input. A failure affecting both open directions supplies the same original cause to each callback, with a clear between them. Closed follows both closures exactly once. A value saved in Context survives listener release.

### Incoming connection and listener transfer

The client supplies the server factory and the connection listener. The service manages the accepted connection.

```mermaid
sequenceDiagram
    participant S as Service
    participant C as Client
    Note over S,C: The server has accepted a new connection
    S->>C: Call Create_Listener for this connection
    C-->>S: Transfer a fresh non-null Connection_Listener
    S->>S: Store the listener in the connection slot
    S->>C: Deliver Connected first with both directions open
    C->>C: Initialize the connection in Context
    C-->>S: Return
    Note over S,C: Stream events now follow the same rules as for an outgoing connection
```

## 7. Deployment view

Consumers rebuild the library and application together on Linux. Replace old Listener and Listener_Access references, instantiate listeners before managers, update factories and change closure parameters to Boolean. Migrate the README, both examples, tests and proof instantiation in the same release. No compatibility adapter, service rollout or data migration is involved.

Use the build, test and proof results in §10 as release evidence. No production telemetry or persistent diagnostic history is added. A rollback requires matching application and library revisions.

## 8. Crosscutting concepts

| Concept | Convention | Where defined |
|---|---|---|
| Ownership | Caller retains immediate failures. Manager owns admitted listeners through terminal return. | ADR-0005 |
| Isolation | Current_Error defaults to No_Error. Set and clear operations preserve pending events and lifecycle state. Stream operations preserve the active snapshot. | ADR-0003 |
| Error reporting | Check Is_Error before reading Value. Preserve kind and code. No additional operating-system query or exception translation. | Network.Errors and ADR-0001 |
| Serialization | Process_Events and Shutdown dispatch serially per Manager. Callbacks return normally under the existing SPARK model. | Network.Generic_Managers |
| Security | Review ownership transfer and isolation across streams and slot reuse. No personal fields or new identity checks. | Specification §6.1 |
| Proof | Keep class-wide readiness and closure preconditions, Global contracts and the private Connection_Data predicate. Validate the membership guard before conversion. | ADR-0001 and Network.Connections |

## 9. Architecture decisions

| # | Title | Status | Section |
|---|---|---|---|
| 0001 | [Expose TCP diagnostics through both stream views](adr/0001-expose-tcp-diagnostics-through-both-stream-views.md) | Accepted | §4 |
| 0002 | [Define connection listeners in Generic_Managers](adr/0002-define-connection-listeners-in-generic-managers.md) | Accepted | §4 |
| 0003 | [Scope Current_Error to directional callbacks](adr/0003-scope-current-error-to-directional-callbacks.md) | Accepted | §4 |
| 0004 | [Pass the listener instance to managers](adr/0004-pass-the-listener-instance-to-managers.md) | Accepted | §4 |
| 0005 | [Retain typed ownership in manager slots](adr/0005-retain-typed-ownership-in-manager-slots.md) | Accepted | §5 |

## 10. Quality requirements

| When | Then (specification §6) | How to verify |
|---|---|---|
| Directions end independently in either order or share a failure | 0 stale or misattributed causes | Compare flags, kind and code for AC-02 through AC-04. Repeat queries before return and check copies after Closed. Include descriptor release, another healthy stream, clean callbacks and valid queries outside delivery. |
| Process_Events and Shutdown handle multiple connections | At most 1 active callback per Manager | Count entries and exits per Manager in Context, record peak depth and check the terminal trace including cancellation. |
| The Library maintainer proves changed units at Silver | 0 newly unproved runtime checks in changed units | Compare individual GNATprove findings with revision 2e71885 using identical toolchain, project switches and proof settings. Map relocated declarations and include Network.Proof_Instantiation. |

For specification §7, compile a protocol implementing only the five stream callbacks with no transport error parameters. Compile separate negative cases for stream-only Connect and factory returns, and for each missing setup primitive. Check the intended diagnostic against a positive connection client. Inventory consumers at 2e71885, build both examples and run `alr -C testsuite/ run` after `alr build`. Verify all affected consumers migrated.

## 11. Risks and technical debt

| Risk | Severity | Mitigation | Owner |
|---|---|---|---|
| A typed TCP argument makes the package-qualified overload ambiguous | Medium | Use prefixed dispatch for TCP views and compile both recommended forms. | Library maintainer |
| A second listener instantiation breaks type identity | Medium | Share one instance across each protocol and its managers. Build the proof client and both examples. | Library maintainer |
| Slot reuse or descriptor release exposes the wrong cause | High | Exercise both final directions, shared failures, clean reuse and a healthy peer stream during security review. | Library maintainer |
| Interface conversion or generic changes introduce proof regressions | High | Compare findings under §10 before merge and keep the cast membership-guarded. | Library maintainer |

[Specification §8](spec.md) is resolved by ADR-0001. The original checklist remains in the upstream document. No architectural question was deferred. The overload restriction is accepted and documented in ADR-0001.

## 12. Glossary

Definitions follow the [project glossary](../../../CONTEXT.md) and [feature glossary](CONTEXT.md).

| Term | Meaning |
|---|---|
| Context | Application-defined state passed through Manager operations and callbacks. |
| Stream | A bidirectional byte connection to a remote peer. |
| Stream_Listener | A Listener for Can_Read, Can_Write, Input_Closed, Output_Closed and Closed without setup or transport diagnostics. |
| Connection_Listener | A Stream_Listener that also receives Connected on establishment and Rejected on an unsuccessful outgoing attempt. |
| Last_Error | The failed direction’s cause during its closure callback and No_Error on every other valid query. |
| Optional_Error | No_Error or a failure carrying an Error kind and original operating-system code. |
| Current_Error | Private snapshot exposed by Last_Error for the active directional closure. |
| Silver | SPARK proof of absence of runtime errors. |
