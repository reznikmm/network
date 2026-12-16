---
status: Draft
owner: "Max Reznik"
reviewers: ["Tech Lead", "Security Lead"]
updated_at: "2026-12-16"
feature_size: "M"
target_surfaces: [library-sdk]
---

# Software Architecture Document — network-server

## 1. Introduction and goals

**Intent.** Extend the existing Manager to accept incoming TCP connections alongside outgoing connections, sharing one event loop and the same Listener and Stream semantics. Demonstrate a complete exchange with a runnable echo server while preserving Silver proof and existing client behavior.

**Quality goals, in priority order**

1. **Silver proof and trusted boundary.** Prove the library and echo server at Silver, document every Trusted contract and retain the existing proof scope (N1, N2, N6).
2. **Resource ownership and recovery.** Release every descriptor and owned object exactly once and recover from capacity exhaustion without restarting the listening socket (N3, N7).
3. **Reliable bidirectional communication.** Preserve client behavior, deliver the complete payload and demonstrate repeatable operation with both directions sharing one Manager (N4, N5, AC-16).

**Stakeholders**

| Role | Interest | Sign-off owner |
|---|---|---|
| Library maintainer | Maintains the architecture, proof and regression coverage | Yes |
| Application developer | Implements Server_Listener and Listener and drives the Manager | No |

## 2. Constraints

**Technical**

- Ada 2022, Alire 2.1.1, GNAT 16.1.0, GPRbuild 26.0.1 and GNATprove 16.2.0, matching the existing [CI configuration](../../../.github/workflows/ci.yml).
- Linux, non-blocking TCP sockets, numeric IPv4 addresses and `epoll`.
- SPARK Silver for the entire library and echo server example. Only operating system call bindings may be excluded from analysis.
- One `Network.Generic_Managers.Manager`, one poll set and one bounded slot array shared by listening sockets and incoming and outgoing connections.
- No `sparklib` containers in this milestone.
- `Server_Listener` primitives use `Global => null` and the existing generic `Context`. The factory transfers ownership of a fresh, non-null `Listener_Access`.
- Listening sockets remain active until Manager shutdown. Port zero and application-defined admission policies are outside scope.

**Organisational**

- The Library maintainer develops and verifies the feature on `topic/server`.
- No external deadline or API stability commitment.
- All acceptance criteria and quality targets must be verified before merging.

**Conventions**

- Follow [AGENTS.md](../../../AGENTS.md) and existing `Network.*` package conventions.
- Represent failures as Error values carrying an Error kind and an operating system error code.
- Preserve sequential callback dispatch and explicit ownership transfer.
- Keep proof settings in the project files. No suppressed warnings or proof justifications.

**Regulatory / external**

- Treat payloads as confidential and peer addresses as potentially identifying metadata.
- Never persist or log payloads or peer addresses in the library.
- Authentication and authorization remain application responsibilities.
- Security review is required before merging.

## 3. Context and scope

The network library runs inside the host application. The application drives one Manager for both connection directions and supplies the Context and callback implementations. The echo server is a host application that demonstrates this contract.

<!-- Existing Manager owns one poll set and bounded slot and event arrays. See source/network-generic_managers.ads. -->

| Actor or system | Type | Interaction |
|---|---|---|
| Application developer | Person | Implements the host application, including Server_Listener and Listener. |
| Library maintainer | Person | Reviews Trusted contracts and verifies the library and example. |
| Host application | External code in the same process | Calls Listen, Connect, Process_Events and Shutdown. Receives callbacks through the supplied objects. |
| Linux kernel | External system | Handles sockets, epoll readiness and TCP transport. |
| Remote peer | External system | Initiates or receives IPv4 TCP connections. Either endpoint can run on loopback. |
| GNATprove | Verification tool | Checks the library and echo server at Silver. |
| GitHub CI | Build system | Runs proof and regression checks. |

**Trust boundary.** The library validates listening addresses before opening a socket. Peer data and metadata are untrusted. The factory receives the remote endpoint only for admitted connections. The application controls access to its resources. Silver proof relies on documented Trusted contracts at the operating system bindings.

```mermaid
C4Context
    title network-server system context
    Person(developer, "Application developer")
    Person(maintainer, "Library maintainer")
    System(network, "network library", "Asynchronous TCP client and server support")
    System_Ext(host, "Host application", "Includes the echo server example")
    System_Ext(kernel, "Linux kernel", "Sockets and epoll")
    System_Ext(peer, "Remote peer", "Untrusted TCP endpoint")
    System_Ext(prover, "GNATprove", "Silver proof")
    System_Ext(ci, "GitHub CI", "Build and verification")
    Rel(developer, host, "Implements Context and callbacks")
    Rel(maintainer, network, "Develops and reviews Trusted contracts")
    Rel(host, network, "Drives one Manager", "Ada API")
    Rel(network, host, "Invokes factory and event callbacks", "Ada")
    Rel(network, kernel, "Manages sockets and waits for readiness", "System calls")
    Rel(kernel, peer, "Exchanges bytes", "TCP over IPv4")
    Rel(ci, prover, "Runs proof checks")
    Rel(prover, network, "Checks library at Silver")
    Rel(prover, host, "Checks echo server example at Silver")
```

## 4. Solution strategy

**Target surface.** The feature extends the existing Ada library (`library-sdk`). The runnable echo server demonstrates the library API and provides an additional Silver proof target. Its lifecycle and configuration belong to the example application.

**Slot ownership.** Use a discriminated record with four states. The discriminant identifies the Manager's responsibility. The Connection tracks transport state separately. This keeps listening sockets outside Stream semantics and makes the two ownership alternatives mutually exclusive ([ADR-0001](adr/0001-use-four-discriminated-slot-states.md)).

| Slot kind | Owned resources | Transition |
|---|---|---|
| `Available` | None | Successful Listen, Connect or admission installs the corresponding variant. |
| `Listening` | Listening socket and Server_Listener | Remains active through accept failures and overload until Shutdown. |
| `Connecting` | Outgoing Connection and Listener | Becomes Connected on establishment or Available after rejection and cleanup. |
| `Connected` | Established Connection and Listener of either direction | Becomes Available after terminal delivery and cleanup. |

The last two kinds share one variant branch. During terminal delivery the slot retains its kind even when the transport reaches Released and then Closed. Shutdown releases both kinds of owned callbacks before the Manager can reopen.

**Listening readiness.** Register listening sockets for level-triggered input. Attempt one non-blocking accept per ready listening socket per wait. Keep edge-triggered readiness for all data connections. This bounds acceptance work while letting the kernel report a nonempty queue again ([ADR-0002](adr/0002-use-level-triggered-listening-sockets.md)).

**Admission.** After accept, close an excess socket before reporting Resources_Exhausted. With capacity available, use `Network.Connections.Adopt` to register and initialize the connection before calling the factory. On success, install the returned Listener and Connection together and deliver Connected first through the ordinary event path. This preserves the client Watch contract and keeps failed registration out of application object creation ([ADR-0003](adr/0003-adopt-accepted-sockets-before-calling-the-factory.md)).

## 5. Building block view

The library runs in the host process. The Manager owns the callback objects and coordinates admission. Private transport packages handle sockets and polling. Only operating system bindings cross the proof boundary. All state lives in memory.

**Package responsibilities** ([ADR-0004](adr/0004-isolate-listening-sockets-in-a-private-package.md))

```text
source/
├── Network.Generic_Managers   Listen, Server_Listener, slot ownership and dispatch
├── Network.Addresses          Numeric IPv4 endpoint validation
├── Network.Errors             Error kinds including Address_In_Use
├── Network.Listening_Sockets  Open, bind, listen, register, accept and close
├── Network.Connections        Adopt and established connection lifecycle
├── Network.Streams            Shared bidirectional byte interface
├── Network.Polls              Poll set and registration modes
├── Network.Linux              System call bindings and error translation
└── Network.Proof_Instantiation  Concrete Manager instance for proof
examples/tcp_echo_server/      Host application and proof target
testsuite/                     Client regression and server scenarios
```

Network.Listening_Sockets returns an accepted descriptor and remote endpoint to the Manager. The Manager either closes the excess descriptor or transfers it to Adopt. The transport packages do not invoke application callbacks.

```mermaid
C4Container
    title network-server building blocks
    Person(developer, "Application developer")
    Person(maintainer, "Library maintainer")
    System_Ext(host, "Host application", "Runs the event loop in the application process")
    System_Ext(kernel, "Linux kernel", "TCP sockets and epoll")
    System_Ext(peer, "Remote peer", "IPv4 endpoint")
    System_Boundary(network, "network") {
        Container(library, "network library", "Ada 2022 and SPARK", "One Manager for incoming and outgoing connections")
    }
    Rel(developer, host, "Supplies Context and callbacks")
    Rel(maintainer, library, "Verifies the library")
    Rel(host, library, "Drives the Manager", "Ada API")
    Rel(library, host, "Calls Server_Listener and Listener", "Ada")
    Rel(library, kernel, "Registers sockets and handles readiness", "System calls")
    Rel(kernel, peer, "Exchanges bytes", "TCP over IPv4")
```

## 6. Runtime view

### 6.1 Admission and shared event processing

Each Process_Events call uses five phases ([ADR-0005](adr/0005-process-existing-connections-before-accepting-new-ones.md)).

1. Wait once, using zero timeout when events are already pending.
2. Apply the returned events for existing connections before reusing any slot.
3. Drain their pending events, including those caused by callbacks. Free completed slots after terminal callbacks return.
4. Revisit the wait results for listening sockets only. Attempt one accept per ready listening socket. Complete each factory or failure callback before starting another.
5. Deliver pending events for newly admitted connections, starting with Connected and both Stream directions open.

A successful Listen transfers ownership only after registration. On failure the caller retains the Server_Listener, the attempt leaves no socket or slot allocated and no callback runs. The following sequence shows a successful exchange with both endpoints under one Manager (AC-01, AC-06–08, AC-11, AC-15).

```mermaid
sequenceDiagram
    actor Dev as Application developer
    participant Host as Host application
    participant Lib as network library
    participant OS as Linux kernel
    Dev->>Host: Run the shared Manager loopback scenario
    Host->>Lib: Listen on a numeric IPv4 endpoint
    Lib->>OS: Bind, listen and register
    OS-->>Lib: Registration succeeds
    Lib-->>Host: Clear the caller's owning reference and return success
    Host->>Lib: Connect to the listening endpoint
    Lib->>OS: Start and register the outgoing connection
    Host->>Lib: Drive Process_Events
    Lib->>OS: Wait for readiness
    OS-->>Lib: Return ready sockets
    Lib->>Lib: Handle existing events and finish their callbacks
    Lib->>OS: Accept and register the incoming socket
    OS-->>Lib: Registration succeeds
    Lib->>Host: Invoke factory with peer endpoint and Context
    Host-->>Lib: Transfer fresh Listener
    Lib->>Lib: Install Connected slot
    Lib->>Host: Deliver Connected with both directions open
    Host-->>Lib: Return from callback
    loop Until both connections close
        Host->>Lib: Drive the shared Manager
        Lib->>Host: Deliver one event at a time
        Host-->>Lib: Exchange bytes and finish each direction
    end
```

### 6.2 Overload and recovery

The listening registration survives every branch. Each successful accept yields a separate descriptor. The Manager closes it on overload and Adopt closes it on registration failure. A would-block result produces no failure callback (AC-09, AC-10, N7).

```mermaid
sequenceDiagram
    actor Dev as Application developer
    participant Host as Host application
    participant Lib as network library
    participant OS as Linux kernel
    Dev->>Host: Exercise admission under load
    Host->>Lib: Process a ready listening socket
    Lib->>OS: Attempt non-blocking accept
    alt Queue empty
        OS-->>Lib: Would block
    else Actual acceptance failure
        OS-->>Lib: Return operating system error
        Lib->>Host: Accept_Failed with original error code
    else Accepted with no free slot
        OS-->>Lib: Return accepted descriptor
        Lib->>OS: Close excess descriptor
        Lib->>Host: Accept_Failed with Resources_Exhausted
        Host-->>Lib: Return without a factory call
        Host->>Lib: Continue processing until a connection closes
        Lib->>Lib: Release completed slot
        Host->>Lib: Process a fresh arrival
        Lib->>OS: Accept and register using recovered capacity
        OS-->>Lib: Registration succeeds
        Lib->>Host: Invoke factory
        Host-->>Lib: Transfer fresh Listener
        Lib->>Host: Deliver Connected and resume echo processing
    else Accepted with capacity but registration fails
        OS-->>Lib: Return accepted descriptor
        Lib->>OS: Register accepted descriptor
        OS-->>Lib: Return registration error
        Lib->>OS: Close descriptor inside Adopt
        Lib->>Host: Accept_Failed with registration error
    end
```

### 6.3 Single-pass shutdown

Shutdown performs no waits or accepts. It visits slots once in index order. Each completed iteration leaves all visited slots Available. A Server_Listener may be released before or after the Listeners it created. Application callbacks must be independent of that ordering. After the pass the Manager closes the poll set and can be initialized again (AC-12, AC-14).

```mermaid
sequenceDiagram
    actor Dev as Application developer
    participant Host as Host application
    participant Lib as network library
    participant OS as Linux kernel
    Dev->>Host: End the server run
    Host->>Lib: Shutdown with Context
    loop Each slot in index order
        alt Listening
            Lib->>OS: Remove registration and close listening socket
            Lib->>Lib: Free Server_Listener
        else Connecting or Connected
            Lib->>Lib: Finish connection and release remaining socket resources
            Lib->>Host: Deliver required end events and Rejected or Closed in order
            Host-->>Lib: Return from final callback
            Lib->>Lib: Free Listener
        else Available
            Lib->>Lib: Leave slot empty
        end
        Lib->>Lib: Establish Available for the visited slot
    end
    Lib->>OS: Close poll set
    Lib-->>Host: Manager closed and reusable
```

### 6.4 Listen result and ownership

The client is the host application, the service is the library and the external system is the operating system. Each call returns before the application needs to process events (US-01, US-04, AC-01–05, AC-13).

```mermaid
sequenceDiagram
    participant C as Client
    participant S as Service
    participant X as External system
    Note over C,S: Start with an open Manager and a caller-owned Server_Listener per attempt
    loop For each Listen attempt
        C->>S: Listen on an address and port with a Server_Listener
        alt Invalid numeric IPv4 endpoint or port zero
            S-->>C: Return Invalid_Address with operating system code zero
        else Valid endpoint and no free slot
            S-->>C: Return Resources_Exhausted
        else Valid endpoint and a free slot
            S->>X: Open, bind, listen and register, stopping at the first error
            alt Registration succeeds
                X-->>S: Confirm registration
                S->>S: Assign one slot and take ownership of the Server_Listener
                S-->>C: Clear the owning reference and return success without waiting for a peer
                Note over C,S: The old reference no longer grants access
            else Bind reports an exclusively occupied endpoint
                X-->>S: Report the operating system error
                S->>X: Close the new socket
                S-->>C: Return Address_In_Use with the original code
            else Other setup failure
                X-->>S: Report the setup error
                S->>X: Release any resources acquired by this attempt
                S-->>C: Return the setup error
            end
        end
        Note over C,S: On failure the caller retains ownership. No callback runs and no new slot or socket remains.
    end
    Note over C,S: With two free slots, two successes keep both listeners active. A third valid attempt returns Resources_Exhausted.
```

### 6.5 Loopback echo and half-close

Both Listeners run in the same application. Each callback returns before the next begins. The loop groups work across calls to Process_Events without prescribing which endpoint becomes ready first (US-02, US-04, AC-06–08, AC-11–12, AC-15).

```mermaid
sequenceDiagram
    participant C as Client
    participant S as Service
    Note over C,S: Start after registration of the accepted socket in the shared Manager (§6.1)
    S->>C: Call the matching factory once with remote IPv4 address, port and Context
    C-->>S: Supply a fresh non-null Listener
    S->>C: Deliver Connected first with both Stream directions open
    C-->>S: Return from Connected
    loop While either connection remains open
        C->>S: Drive Process_Events
        alt A direction is ready
            S->>C: Deliver Can_Read or Can_Write for an open direction
            C->>S: Send known nonempty bytes, echo received bytes in order or drain replies while sending
            S-->>C: Report the actual byte count
            C-->>S: Retain unsent bytes and return from the callback
        else An endpoint finishes sending during a callback
            S->>C: Dispatch the callback that completes sending
            C->>S: Close output after the last request byte or after input ends and all echoes are sent
            S-->>C: Return immediately with input unaffected
            C-->>S: Finish the callback
            S->>C: Deliver Output_Closed once
            C-->>S: Return from Output_Closed
        else The peer ends output and all input has been read
            S->>C: Deliver Input_Closed once without error
            C-->>S: Return without discarding pending output
        end
        opt Both directions of a connection have closed
            S->>C: Deliver Closed once as the final event
            C-->>S: Return from Closed
            S->>S: Release that Listener and its slot
        end
    end
    Note over C,S: Never deliver readiness for a closed direction
    C->>C: Compare the complete reply with the original payload byte for byte
    Note over C,S: Both connections closed cleanly. The reply has identical length, content and order.
```

### 6.6 Client regression run

The testsuite acts as the client of the extended library. The maintainer runs `alr -C testsuite/ run` from the repository root and checks the report against the original client expectations (US-06, AC-16).

```mermaid
sequenceDiagram
    participant C as Client
    participant S as Service
    Note over C,S: Start with server support enabled and all existing client scenarios registered
    loop For each existing client scenario
        C->>S: Exercise the original client operations
        S-->>C: Return results and deliver applicable events
        C->>C: Compare observations with the unchanged expectations
        alt Expected behavior including expected failures
            C->>C: Count the scenario as passed
        else Unexpected result or event sequence
            C->>C: Record the failed scenario in the test results
        end
    end
    C->>C: Print the test report
    Note over C,S: AC-16 passes only if every original client scenario ran and passed
```

**Static verification (AC-17).** Silver proof runs outside the execution of the scenarios. Check the library and echo server proof reports separately. Both must show zero unproved runtime checks.

## 7. Deployment view

**Topology**

The network library runs inside the host application's Linux process. The existing [network.gpr](../../../network.gpr) builds a static library by default. The library introduces no additional processes, background services or external infrastructure.

The echo server in `examples/tcp_echo_server` is a standalone executable linked against the library. The application initializes the Manager, starts listening and drives the event loop.

**Monitoring**

| Aspect | Mechanism |
|---|---|
| Listening failures | Error returned by Listen |
| Acceptance failures | Server_Listener.Accept_Failed |
| Connection failures | Existing Listener callbacks |
| Descriptor lifetime | Testsuite checks against N3 and N7 |
| Proof coverage and duration | GNATprove reports against N1, N2 and N6 |

**Capacity and scaling**

The application sets Capacity when it declares the Manager. Each listening socket and each active connection consumes one slot. The library does not automatically resize the slot array or distribute connections across processes.

**Build and verification**

Follow the [tcp_client manifest](../../../examples/tcp_client/alire.toml) and [project file](../../../examples/tcp_client/tcp_client.gpr). Give the echo server its own Alire crate, `alire.toml` and `tcp_echo_server.gpr`. Pin the network dependency to `../..`. Use `src/tcp_echo_server.adb` as the main unit, Alire-generated configuration in `config/`, profile-specific objects under `.obj/` and the executable in `bin/`.

Match the client's Ada 2022 build switches and GNATprove settings (`-j0`, `--level=1`, `--checks-as-errors=on`, `--warnings=error`). Verify the library, concrete proof instantiation and echo server, and run the regression testsuite. Measure the example proof time separately from the library proof (N6).

## 8. Crosscutting concepts

| Concept | Convention | Basis |
|---|---|---|
| Logging | The library neither logs nor persists payloads or peer addresses. | Spec §6.1 |
| Authentication and authorization | The application decides access. Admission alone grants no privileges. | Spec §6.1 |
| Error handling | Listen returns setup errors directly. Accept_Failed reports failures after startup. | AC-02–04, AC-09–10 |
| Ownership | Transfer only on successful Listen. Clear the caller’s reference. Release owned objects exactly once. | AC-01, AC-13–14 |
| Identification | A slot index identifies a socket for its registration lifetime. | ADR-0005 |
| Internationalisation | Description returns a fixed nonempty English text for each Error kind. | Network.Errors |
| Observability | Application callbacks and return values expose failures. | §7 |
| Events | Callbacks run sequentially, including factory, failure and terminal callbacks. | AC-12 |
| Capacity | All sockets share a fixed slot array. Close excess connections before notification. | AC-05, AC-09 |
| Proof | Verify at Silver and document every Trusted contract. Keep Manager and polling logic in scope. | N1, N2 |

**Error conversion.** Extend the [client mapping](../network-spark/sad.md#8-crosscutting-concepts) in Network.Linux.To_Error. Every EADDRINUSE becomes Address_In_Use, including on outgoing connections. Preserve the kernel code and all other mappings ([ADR-0006](adr/0006-map-address-in-use-in-the-shared-error-converter.md)). Invalid input and local capacity exhaustion use code zero. A kernel resource failure retains its nonzero code. A would-block result on accept means no work is available.

## 9. Architecture decisions

| # | Title | Status | Section |
|---|---|---|---|
| 0001 | [Use four discriminated slot states](adr/0001-use-four-discriminated-slot-states.md) | Accepted | §4 |
| 0002 | [Use level-triggered listening sockets](adr/0002-use-level-triggered-listening-sockets.md) | Accepted | §4 |
| 0003 | [Adopt accepted sockets before calling the factory](adr/0003-adopt-accepted-sockets-before-calling-the-factory.md) | Accepted | §4 |
| 0004 | [Isolate listening sockets in a private package](adr/0004-isolate-listening-sockets-in-a-private-package.md) | Accepted | §5 |
| 0005 | [Process existing connections before accepting new ones](adr/0005-process-existing-connections-before-accepting-new-ones.md) | Accepted | §6 |
| 0006 | [Map address in use in the shared error converter](adr/0006-map-address-in-use-in-the-shared-error-converter.md) | Accepted | §8 |

## 10. Quality requirements

The following scenarios use the targets and measurements from [specification §6](spec.md#6-non-functional-requirements). Record the first integrated results and compare them with the final run using the same checks. Before merging, verify N1–N7, require 17 of 17 acceptance criteria and zero client regressions, and complete the security review.

### QG-1. Silver proof and trusted boundary

| ID | When | Then | How to verify |
|---|---|---|---|
| N1 | The Library maintainer runs Silver verification on the extended library and echo server. | Zero unproved checks, flow errors or flow warnings in the library and echo server example. No suppressed warnings or proof justifications. | Inspect proof reports for all non-generic units, dedicated proof instantiations of generic units and the example. Review sources and proof settings for suppressions. |
| N2 | The binding inventory and SPARK exclusions are reviewed after adding server operations. | Document 100% of Trusted contracts. Only operating system call bindings may be excluded from SPARK analysis. | Compare the trusted contract list with the bindings and all analysis exclusions. Verify that Manager and polling logic remain in scope. |
| N6 | The Library maintainer runs the full library proof on the maintainer’s machine. | Full library proof completes in at most 10 minutes on the maintainer’s machine. | Measure elapsed wall time with the project proof settings. Report example proof time separately. |

### QG-2. Resource ownership and recovery

| ID | When | Then | How to verify |
|---|---|---|---|
| N3 | Incoming connections on one listening socket undergo orderly closes and peer resets. | Zero growth in open descriptors after 1,000 incoming connection and close cycles. | Count process descriptors on loopback with the same listening socket active before the first cycle and after the last connection closes. Include orderly closes and peer resets. |
| N7 | The Manager runs out of slots, closes an excess connection and later regains capacity. | 100 consecutive overload and recovery cycles with no leaked resources or failed recoveries. | Fill all slots, observe AC-09, release a connection and complete a fresh echo exchange without restarting the listener. After each cycle compare descriptor and live Listener counts with the listening-only baseline. |

### QG-3. Reliable bidirectional communication

| ID | When | Then | How to verify |
|---|---|---|---|
| N4 | The loopback client sends a deterministic payload and drains replies while sending. | Echo 16 MiB with zero missing, extra or changed bytes. | Send a deterministic payload over loopback, drain replies while sending and compare the entire response with the original byte sequence. |
| N5 | The client and server exchange bytes and close through the same Manager (AC-15). | 100 consecutive successful runs of AC-15. | Repeat the shared Manager loopback scenario and record every outcome. |

## 11. Risks and technical debt

| ID | Risk | Severity | Mitigation | Owner |
|---|---|---|---|---|
| R1 | The real Connection and Manager invariants may complicate changes of slot discriminant. | Medium | Initialize all slots explicitly as Available. Repeat the [isolated proof](adr/0001-use-four-discriminated-slot-states.md#proof-experiment) with the real types. GNATprove FSF 16.2.0 discharged 24/24 checks in the model. | Library maintainer |
| R2 | Slot kind and transport state may diverge during establishment or terminal delivery. | High | Specify and prove the allowed transitions, including Released while a terminal callback is pending. | Library maintainer |
| R3 | Admission failure may leak or double-close a descriptor. | High | Test each handoff and registration failure, check descriptor counts and verify the cleanup contracts. | Library maintainer |
| R4 | Persistent resource errors can cause repeated immediate wakeups and failure callbacks. | Medium | Limit each ready listening socket to one attempt per wait. Exercise repeated failures and check progress on other sockets. | Library maintainer |
| R5 | Factory allocation may raise Storage_Error outside the allocation model of GNATprove. | Medium | Document the assumption of sufficient storage and provision the factory for the configured capacity. | Application developer |
| R6 | Address_In_Use may break exhaustive case statements over Error_Kind. | Low | Update Description, compile client code and run the original scenarios. | Library maintainer |
| R7 | Another process may claim the test port before Listen. | Low | Follow the testsuite's Unused_Port convention and report binding failures explicitly. | Library maintainer |

**Accepted technical debt**

- Individual listening sockets remain active until Manager shutdown.
- Port zero and automatic endpoint discovery are deferred.
- Persistent acceptance failures have no automatic retry backoff.

## 12. Glossary

The [project glossary](../../../CONTEXT.md) and [server glossary](CONTEXT.md) define the roles and domain terms used here.

| Term | Meaning |
|---|---|
| Application developer | a person who writes code that uses the library: implements Listeners, defines the Context, and drives the Manager. |
| Context | an application-defined type, given to the library as a generic formal parameter and passed through every call, that is the only way library and Listener code reach global resources and application state. |
| Error kind | a value from a finite set of error categories, returned together with the operating-system error code, that reports why an operation failed. |
| Library maintainer | a person who develops the library and proves it at the Silver level. |
| Listener | an application object whose callbacks the Manager calls on events of a connection and its Stream (connected, rejected, can read, can write, input closed, output closed, closed). |
| Manager | the library object that owns every connection, Stream and Listener handed to it, waits for operating-system events, and dispatches them to Listeners. |
| Silver | the SPARK proof level at which the proof tool shows absence of runtime errors (no exceptions, no overflow, no out-of-range access). |
| Stream | one bidirectional byte connection to a remote peer, through which the application reads and writes. |
| Trusted contract | a contract on an operating-system call that the proof assumes rather than proves. |
| Server_Listener | an application object that creates a fresh Listener for each admitted connection and receives notifications of failures while accepting connections. |
