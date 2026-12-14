---
status: Draft
owner: "Max Reznik"
reviewers: ["Max Reznik"]
updated_at: "2026-12-12"
feature_size: "S"
target_surfaces: [library-sdk]  # filled in §4 — subset of: backend-service | web-frontend | mobile-app | desktop-app | cli | worker | library-sdk. Read (never re-derived) by api/sequences/tasks/plan-tests/review → _shared/surfaces.md
---

# Software Architecture Document — network-spark

<!-- 12 Arc42 sections. Empty section → <!-- N/A: <one-line reason> -->. -->
<!-- C4 Context (L1) lives inline in §3. C4 Container (L2) lives inline in §5. -->
<!-- Numbers in §10 come VERBATIM from spec.md §6 NFR — no inventing, no rounding. -->

## 1. Introduction and goals

<!-- 🎯 Why: durable memory of «what + the three dominant qualities + who cares». A year from
     now nobody recalls which three qualities were critical for this system.
     📋 Write: 1 ¶ intent + 3 lines of top-3 quality goals + a stakeholders table.
     ¶4 is the override slot — critic `Override` resolutions emit «Decision override: <headline>
     — rationale: <reason>» bullets here so downstream skills see the deliberate choice. -->

**Intent.** Build `network` as an asynchronous TCP client library written entirely in SPARK and proved at the Silver level, so that the Library maintainer can show that no exception escapes the library, and Application developers can write and prove event-driven client code (Listeners) that handles every failure as an Error kind value. v1 is the thin slice from spec §1: an outgoing IPv4 connection on Linux with epoll, a write, a read until the peer ends the stream, and a close.

**Top-3 quality goals (1-liners; full scenarios in §10):**

1. **Honest proof** — 0 unproved checks at Silver, every trusted contract listed in one place, and nothing but operating-system call bindings excluded from analysis (spec N1, N2, AC-14).
2. **Exactly one terminal event, no leak** — every connection reaches exactly one terminal event (rejected or closed) and releases its descriptor, Listener and Manager registration; progress of a connection is not guaranteed (spec §2, AC-03, AC-06, AC-07, AC-18, N3).
3. **Faithful event delivery under real I/O** — partial reads and writes, at least one readiness event per transition to ready (extra ones allowed, a read or write then returns zero bytes), no re-entrant callbacks, stable against a real peer (spec AC-04, AC-05, AC-16, AC-17, N4, N5).

When two options conflict in later sections, the higher goal wins. Proof time (spec N6) is tracked as a fourth scenario in §10.

**Stakeholders.**

| Role | Interest | Sign-off owner? |
|---|---|---|
| Library maintainer | Develops and proves the library; owns the trusted-contract list | Yes (SAD approval; also acts as Tech Lead) |
| Application developer | Writes Listeners, defines the Context, drives the Manager; proves own client code | No |

<!-- Decision overrides (¶4) — populated by the critic resolution loop, empty otherwise. -->

- Decision override: the `AGENTS.md` rule «use predefined Ada container packages» does not apply to this feature: v1 uses no container, and `Ada.Containers` stays excluded — rationale: the owner's constraint in spec §1 (whole library in SPARK; Listeners and connections kept in a bounded slot array) takes precedence (2026-12-12).

(The earlier override on `sparklib` containers was retired on 2026-12-12: the spec itself dropped the requirement in clarify.)

## 2. Constraints

<!-- 🎯 Why: §4 strategy only works when §2 has fixed WHAT IS ALREADY FIXED — stack, versions,
     deadline, regulatory. This is an input, not an output.
     📋 Write: four blocks — Technical / Organisational / Conventions / Regulatory.
     📌 Pin versions («<datastore> 18», not «<datastore>»); «Q3 deadline — hard», not «ideally».
     Never N/A — every feature inherits at least Conventions + Technical. -->

**Technical.**
- Ada 2022 (`alire.toml`: `Ada_Version = "Ada2022"`), built with Alire (`alr`); crate `network` 0.1.0-dev, library project `network.gpr` (static by default).
- SPARK, proved at the Silver level. The maintainer's machine runs FSF `gnatprove` 16.2 with Why3 1.8.2 and Alt-Ergo 2.6.5 (2026-12-11). CI (§7, `.github/workflows/ci.yml`) pins the same versions: Alire 2.1.1, toolchain `gnat_native=16.1.0 gprbuild=26.0.1`, and `gnatprove=16.2.0` installed with its own prefix; a new release changes the proof result only through a change in the repository (review 2026-12-12, F14).
- No `sparklib` container in v1 (spec §1). Evidence from design, gnatprove on 2026-12-11 (scratch sketch): `SPARK.Containers.Formal.Vectors` instantiated with an owning access-to-class-wide element is rejected («equality on access types» is not allowed in SPARK), and a record wrapping that access with a user-defined `"="` is rejected by the container's own `Copy_Element` instantiation check («"Item" is not writable»). A plain bounded array of records holding owning `Listener'Class` access values inside the Manager proved (13 of 13 checks, generic formal Context). Owning Listener values and the connection state therefore live together in one slot record of a plain bounded array (ADR-0001); a `sparklib` or library-own container may come later.
- Linux only: non-blocking BSD sockets, `epoll`, `errno`.
- Testsuite: separate crate `testsuite/` (`trendy_test`), pinned to the library by path.
- Architecture convention: none established yet (the crate is empty); package names from the read-only prototype (`Network.Managers`, `Network.Polls`, `Network.Streams`) are a reference, not a constraint.

**Organisational.**
- One person (Library maintainer), no deadline and no effort budget (spec §1).
- The API may change freely: v1 is an experiment with no external users and is not published to the crate index (spec §3).

**Conventions.**
- [`AGENTS.md`](../../../AGENTS.md): Ada 2022 syntax; no `null;` exception handlers; no extra subtype conversions; no Indefinite containers; no abbreviations in names; style enforced by `gnatformat`.
- The `AGENTS.md` note «use predefined Ada container packages» does not apply: v1 uses no container, and `Ada.Containers` and Indefinite containers stay excluded (spec §1).
- `gnatprove` settings are stored in the project file (spec N6); no proof-justification annotations (spec N1).
- SPDX headers `Apache-2.0 WITH LLVM-exception` (`REUSE.toml`); code ported from the MIT-licensed prototype is relicensed by its sole author when ported.

**Regulatory / external.**
- None: the library stores no data and touches no personal data (spec §6.1).

## 3. Context and scope

<!-- 🎯 Why: draws the SYSTEM BOUNDARY — who talks to it from outside, where the trust zone ends.
     Without §3, §5 and §8 (authorization) blur — unclear what's «inside» vs «outside».
     📋 Write: 2–3 sentences of business context + an external-systems table + a C4Context block.
     📌 «External: none (deliberate, no third-party in v1)» is itself a decision worth stating.
     Trust boundary — the line past which you don't trust data without checking it.
     Never N/A — greenfield still draws the planned actors + external systems. -->

The library lets an Application developer open outgoing TCP connections to numeric IPv4 peers on Linux and exchange bytes through event callbacks, with every failure returned as an Error kind value and the client code provable at Silver. The Library maintainer develops and proves the library itself and keeps the list of trusted contracts on which that proof rests. The system boundary is the library: the operating system below it is trusted only through listed contracts, and the remote peer beyond the socket is untrusted.

<!-- brownfield: near-empty crate (`source/network.ads` only; `testsuite/` skeleton on `trendy_test`); no `docs/architecture-map.md`; a read-only, non-SPARK prototype on branch `topic/update` @ ee96897 (`Network.Managers`, `Network.Polls`, `Network.Streams`, MIT) is reference material only -->

**External systems (in / out):**

| Actor or system | Type | Interaction |
|---|---|---|
| Application developer | Person | Defines the Context, writes Listeners, instantiates the library, opens the Manager, calls Connect, lets the Manager process events and shuts it down; runs the proof tool over own client code |
| Library maintainer | Person | Develops the library, runs the proof and the testsuite, reviews the trusted-contract list |
| Linux kernel | System (external) | Sockets, `epoll` and `errno` through system calls; the only trusted boundary — the proof assumes the listed trusted contracts here |
| Remote peer | System (external) | TCP endpoint on IPv4; untrusted — may send endless data, end its output or reset the connection; in tests, a loopback peer run by the testsuite |
| GNATprove | System (external tool) | Proves the library and the Application developer's client code at Silver |
| GitHub CI | System (external) | Builds the library, runs the proof and the testsuite on every push |

External: no name resolution, no TLS, no clock in v1 (spec §3 non-goals) — deliberate.

**C4 Context (L1):**

```mermaid
C4Context
    title network-spark — System Context

    Person(appdev, "Application developer", "Writes Listeners and the Context, proves own client code")
    Person(maintainer, "Library maintainer", "Develops and proves the library")

    System(network, "network library", "Asynchronous TCP client library in SPARK, proved at Silver")
    System_Ext(kernel, "Linux kernel", "Sockets, epoll, errno; trusted through listed contracts")
    System_Ext(peer, "Remote peer", "Untrusted TCP endpoint on IPv4")
    System_Ext(prover, "GNATprove", "Proof tool, Silver level")
    System_Ext(ci, "GitHub CI", "Build, proof and testsuite on push")

    Rel(appdev, network, "Instantiates with a Context, connects, handles events", "Ada API")
    Rel(maintainer, network, "Develops, reviews trusted contracts")
    Rel(network, kernel, "Opens sockets, waits for readiness, reads and writes", "system calls")
    Rel(kernel, peer, "Carries bytes", "TCP over IPv4")
    Rel(prover, network, "Proves at Silver")
    Rel(ci, prover, "Runs on every push")
```

## 4. Solution strategy

<!-- 🎯 Why: the 3–4 STRATEGIC PILLARS every ADR grows from. Without §4 each ADR looks random —
     there's no umbrella. ⭐ The densest section — the blast-radius gate fires almost always here
     (decisions are irreversible + multi-module).
     📋 Write: 3–4 choices; each a heading + 2–3 sentences of rationale.
     📌 «Store content as a table of typed blocks» is a pillar — ADR-0001 grows from it. -->

**Target surface:** `library-sdk` — the feature is a library whose contract is its public Ada specifications; the testsuite is a verification harness, not a surface. One surface, so no ADR.

**Top strategic choices (the seeds for ADRs):**

1. **The Manager owns every Listener by moving it in** — a Listener is a limited interface declared in the generic package over the Context, with `Global => null` primitives. The Application developer allocates a Listener and passes the owning access value `in out` to Connect, which leaves it `null` on success (on any Error kind returned by Connect the Application developer keeps it, spec AC-02, AC-02b, AC-03); the Manager keeps it in a slot of a bounded array (capacity is the Manager's discriminant) next to the connection state, and deallocates it after rejected or closed. A full table makes Connect return "resources exhausted". Chosen for QG-1 (shape already proved on a sketch, see §2) and QG-2 (one owner, one release point). A Listener type cannot hold owning access components (SPARK forbids them in tagged extensions), so a Listener keeps its own state by value. → [ADR-0001](adr/0001-move-listeners-into-a-bounded-slot-array.md)
2. **Streams reach Listeners as a class-wide interface** — `Stream` is a limited interface outside the generic; the library's TCP stream is one implementation, and every callback receives `Stream : in out Stream'Class`. This lets an Application developer compose layers (for example a base64 decoder that holds the inner Listener and an in-memory stream by value) and test Listeners without sockets; a decorator sketch proved (11 of 11 checks). → [ADR-0002](adr/0002-pass-streams-to-listeners-as-a-class-wide-interface.md)
3. **One trusted package binds the Linux kernel** — `Network.Linux` has a SPARK specification whose trusted contracts allow every failure the operating-system documentation lists, with `Global => null` and descriptors passed as parameters, so the Context stays the only global path; its body (`SPARK_Mode => Off`) imports the libc functions directly (sockets and `epoll_*`), with codes and flags from `System.OS_Constants`, so every unit of the library can be preelaborated. The specification is the trusted-contract list (QG-1, spec N2, AC-14). → [ADR-0003](adr/0003-bind-the-kernel-through-one-trusted-package-with-direct-libc-imports.md)
4. **Edge-triggered readiness, delivered through pending flags per slot** — `epoll` runs with `EPOLLET`; each slot keeps a set of pending events instead of a queue (an edge sets pending can read or can write; the kernel's "try again", which the Listener sees as zero bytes, changes nothing), so overflow is impossible by construction. Operations called inside a callback only change state and set flags; the Manager delivers pending events one at a time after the callback returns, in an order enforced by the connection state machine (QG-3; spec AC-05, AC-06, AC-16, AC-17). → [ADR-0004](adr/0004-deliver-edge-triggered-readiness-through-pending-flags-per-slot.md)
5. **The Manager is opened and shut down explicitly** — `Initialize` creates the `epoll` set and returns "resources exhausted" if the kernel refuses; Connect, event processing and Shutdown require an open Manager (`Is_Open`), and Shutdown releases every connection and the `epoll` set and leaves the Manager closed, so it can be opened again. Callbacks cannot reach the Manager: they receive only the Stream and the Context, and the Context type is fixed before the Manager type exists (QG-2; spec AC-17, AC-18, N3). → [ADR-0006](adr/0006-open-and-shut-down-the-manager-explicitly.md)

Each tactical decision in later sections should trace to one of these seeds. Tactical decisions that *contradict* a strategic choice are red flags — surface them in §11.

## 5. Building block view

<!-- 🎯 Why: INTERNAL DECOMPOSITION — modules, containers, datastores. The static topology: who
     may talk to whom. Without §5, §6 (the flows) has no vocabulary of participants.
     📋 Write: 1 ¶ on the style (layered / hexagonal / clean / event-driven) + a folder tree + a
     C4Container block.
     📌 Draw ONE Container per declared `target_surface` (frontmatter): a fullstack
     [backend-service, web-frontend] = a backend-API container + a web/SPA container; a
     [backend-service, mobile-app] = the API + the mobile app. The Container(web, …) line below is
     just one surface's container — swap/add per what was declared in §4. → _shared/surfaces.md
     📌 e.g. «web app, content API, media worker, datastore, object store, CDN». -->

Layered library with a thin generic top: everything that does not need the Context is an ordinary (non-generic) SPARK unit, proved once; only the Listener interface and the Manager that calls Listeners are inside the one generic package over the Context, which a dedicated proof instantiation with an arbitrary Context covers (spec US-07, N1). Keeping Context-independent code outside the generic follows from ADR-0002 (the Stream interface does not depend on the Context), keeps proof time within spec N6 because those units are proved once instead of per instantiation, and avoids a gnatprove FSF 16.2 failure («ill-formed JSON file … for data representation») seen on 2026-12-11 with tagged records declared inside a generic package. The only unit outside SPARK analysis is the body of the trusted kernel binding (ADR-0003). Dependencies point downward: generic Manager → TCP stream and polling → trusted kernel binding; error and address values are used by every layer.

**Internal decomposition:**

```
source/
├── network.ads                          Network — root package (Pure)
├── network-errors.ads/.adb              Error kind values (closed set of seven), operating-system code,
│                                        Description
├── network-addresses.ads/.adb           parsing of "a.b.c.d:port" text into an IPv4 address and port
├── network-streams.ads                  Stream — limited interface (ADR-0002), Pure
├── network-linux.ads/.adb               trusted kernel binding; the spec is the trusted-contract list and
│                                        holds the errno to Error kind mapping, the body is
│                                        SPARK_Mode => Off (ADR-0003)
├── network-polls.ads/.adb               epoll set: register, wait, edge events per slot (ADR-0004)
├── network-connections.ads/.adb         TCP stream implementation and per-connection state machine:
│                                        readiness and pending-event flags, end-event order
├── network-generic_managers.ads/.adb    generic over Context: Listener interface, Manager (Capacity),
│                                        Initialize, Connect, event processing, Shutdown,
│                                        release (ADR-0001, ADR-0006)
└── network-proof_instantiation.ads      dedicated proof instantiation with an arbitrary Context
testsuite/src/
├── example client                       Listener + instantiation, proved at Silver (spec AC-13)
├── loopback peer                        test peer on 127.0.0.1 (spec AC-15, N3, N4, N5)
└── scenarios                            trendy_test cases driving the example client
```

Categorization: `Network`, `Network.Errors` and `Network.Streams` are `Pure`; every other unit, including `Network.Generic_Managers` and `Network.Proof_Instantiation`, is `Preelaborate`, and `Manager` has `Preelaborable_Initialization`. This holds because `Network.Linux` imports libc directly and depends only on preelaborated units (ADR-0003).

**C4 Container (L2):**

```mermaid
C4Container
    title network-spark — Containers

    Person(appdev, "Application developer")
    Person(maintainer, "Library maintainer")

    Container_Boundary(library, "network library (library-sdk)") {
        Container(managers, "Network.Generic_Managers", "SPARK, generic over Context", "Listener interface, Manager lifecycle and slots, Connect, event delivery")
        Container(connections, "Network.Connections", "SPARK", "TCP stream implementation, per-connection state machine")
        Container(polls, "Network.Polls", "SPARK", "epoll set, edge events per slot")
        Container(streams, "Network.Streams", "SPARK", "Stream interface")
        Container(values, "Network.Errors and Network.Addresses", "SPARK", "Error kinds, descriptions, IPv4 address parsing")
        Container(linux, "Network.Linux", "SPARK spec, body outside analysis", "Trusted contracts on kernel calls, errno to Error kind mapping")
        Container(proof, "Network.Proof_Instantiation", "SPARK", "Proof instantiation with an arbitrary Context")
    }

    Container(testsuite, "testsuite crate", "Ada and SPARK, trendy_test", "Example client, loopback peer, scenarios")
    System_Ext(kernel, "Linux kernel", "Sockets, epoll, errno")
    System_Ext(peer, "Remote peer", "Untrusted TCP endpoint on IPv4")

    Rel(appdev, managers, "Instantiates with a Context, opens, connects, processes events, shuts down", "Ada API")
    Rel(maintainer, linux, "Reviews trusted contracts")
    Rel(managers, connections, "Owns and drives connections")
    Rel(managers, polls, "Waits for events")
    Rel(connections, streams, "Implements")
    Rel(connections, linux, "Socket calls")
    Rel(polls, linux, "epoll calls")
    Rel(managers, values, "Returns Error kinds, parses addresses")
    Rel(proof, managers, "Instantiates")
    Rel(testsuite, managers, "Instantiates and drives")
    Rel(linux, kernel, "System calls")
    Rel(kernel, peer, "TCP over IPv4")
```

## 6. Runtime view

<!-- 🎯 Why: the RUNTIME FLOW of 1–2 critical scenarios — who talks to whom, when, in what order.
     Without §6, §5 is just boxes with no life.
     📋 Write: a Mermaid sequenceDiagram. Participants are names from §5 (don't invent new ones).
     Messages are semantic («saves a draft»), NO HTTP verbs / paths / status codes — endpoint-level
     sequences arrive at the `api` stage.
     📌 e.g. «author → web: composes draft → web → content API: save». Seed the primary flow(s) here;
     the `sequences` stage then covers every §5 AC (no cap). Never N/A for M+; XS/S keeps ≥1 happy-path flow. -->

Participants are the §5 containers plus the Application developer's code: `Client` is the code that calls the Manager, `Listener` is the Application developer's Listener implementation. All callbacks are called only from the Manager's delivery loop, inside event processing or Shutdown (ADR-0004, spec AC-17).

**Critical flow 1: open, connect, write, read until end, close, shut down (spec AC-01, AC-04, AC-05, AC-08, AC-15, AC-17, AC-18)**

```mermaid
sequenceDiagram
    actor Client as Application developer code
    participant Managers as Network.Generic_Managers
    participant Listener
    participant Connections as Network.Connections
    participant Polls as Network.Polls
    participant Linux as Network.Linux
    Client->>Managers: Initialize
    Managers->>Polls: create the epoll set
    Polls->>Linux: epoll create
    Managers-->>Client: no error, the Manager is open
    Client->>Managers: Connect with "127.0.0.1:port" and an owned Listener
    Managers->>Managers: check that a slot is free
    Managers->>Connections: open a non-blocking connection
    Connections->>Linux: non-blocking socket and connect
    Linux-->>Connections: connect in progress
    Note over Connections,Linux: on a failure reported at once the socket is closed, no slot is taken, Connect returns the Error kind and the caller keeps the Listener
    Managers->>Polls: register the descriptor of the free slot for edge events
    Polls->>Linux: epoll add
    Note over Managers,Polls: the Listener is moved in only after every step that can fail has succeeded (flow 3)
    Managers->>Managers: take the slot, move the Listener in
    Managers-->>Client: no error, Listener access is now null
    Client->>Managers: process events with the Context and a timeout
    Managers->>Polls: wait no longer than the timeout
    Polls->>Linux: epoll wait
    Linux-->>Polls: output ready for the slot
    Managers->>Connections: output edge
    Connections->>Linux: read the socket error status
    Linux-->>Connections: no error
    Connections-->>Managers: pending connected and can write
    Managers->>Listener: connected with the Stream and the Context
    Managers->>Listener: can write
    Listener->>Connections: write the payload
    Connections->>Linux: send without SIGPIPE
    Linux-->>Connections: part of the bytes accepted
    Connections-->>Listener: number of bytes accepted
    Note over Listener,Connections: the rest waits for the next can write
    Managers-->>Client: no pending events left, return
    Client->>Managers: process events again
    Managers->>Polls: wait no longer than the timeout
    Polls->>Linux: epoll wait
    Linux-->>Polls: input ready, the peer has ended its output
    Managers->>Listener: can read
    loop until a read returns zero bytes
        Listener->>Connections: read
        Connections->>Linux: receive
        Linux-->>Connections: bytes, try again, or end of input
        Connections-->>Listener: number of bytes read, zero for try again or end of input
    end
    Note over Connections: try again changes nothing, end of input sets pending input closed
    Managers->>Listener: input closed without error
    Listener->>Connections: close the output direction
    Connections->>Linux: shutdown for writing
    Managers->>Listener: output closed
    Connections->>Linux: discard received data, remove from epoll, close the descriptor
    Managers->>Listener: closed, the last event
    Managers->>Managers: free the Listener and the slot
    Managers-->>Client: no pending events left, return
    Client->>Managers: Shutdown
    Managers->>Polls: close the epoll set
    Polls->>Linux: close the epoll descriptor
    Managers-->>Client: the Manager is closed
```

**Critical flow 2: peer resets the connection (spec AC-07, AC-06)**

Rule: the closed state a Listener can observe on its Stream (`Is_Input_Closed`, `Is_Output_Closed`) never changes for an external cause while a callback is running; only the Manager changes it, between callbacks, right before delivering the matching end event. A precondition a Listener checked at the start of a callback therefore holds for the whole callback (no "can write, write, precondition failed"). The only change during a callback is the Listener's own close output or close (both directions), which that operation's postcondition states; close input changes no closed state: the input direction stays open until the Manager delivers input closed (spec AC-08a, ADR-0007). Read and Write report only the number of bytes (spec AC-04, AC-05): zero means "try again", end of input or a failed connection, and the call does not say which. `Network.Connections` keeps the cause in the slot: "try again" changes nothing; end of input sets a pending input closed without error; a failure (for example a reset) is kept with its operating-system code and sets pending end events that carry its Error kind. After close input, a zero-byte read that ends the input or would have to try again sets a pending input closed without error (ADR-0007); a failure still sets pending end events for both directions with its Error kind (spec AC-07), and shutdown(2) failing with ENOTCONN while no socket error is pending (both ends have ended) is not a failure.

```mermaid
sequenceDiagram
    participant Managers as Network.Generic_Managers
    participant Listener
    participant Connections as Network.Connections
    participant Polls as Network.Polls
    participant Linux as Network.Linux
    alt reset found by a write inside a callback
        Managers->>Listener: can write
        Listener->>Connections: write
        Connections->>Linux: send without SIGPIPE
        Linux-->>Connections: connection reset with its code
        Connections->>Connections: keep reset and the code in the slot
        Connections-->>Listener: zero bytes written
        Note over Listener,Connections: the Stream still reports both directions open until the callback returns
        Listener-->>Managers: callback returns
    else reset found while waiting for events
        Managers->>Polls: wait
        Polls->>Linux: epoll wait
        Linux-->>Polls: error and hang-up for the slot
        Managers->>Connections: error edge
        Connections->>Linux: read the socket error status
        Linux-->>Connections: connection reset with its code
    end
    Connections->>Linux: remove from epoll, close the descriptor
    Connections-->>Managers: pending input closed and output closed with Error kind reset, then closed
    Managers->>Connections: mark input closed
    Managers->>Listener: input closed with reset and the code
    Managers->>Connections: mark output closed
    Managers->>Listener: output closed with reset and the code
    Managers->>Listener: closed
    Managers->>Managers: free the Listener and the slot
```

**Critical flow 3: Connect returns a failure at once (spec AC-02, AC-02b, AC-03, AC-17)**

```mermaid
sequenceDiagram
    actor Client as Application developer code
    participant Managers as Network.Generic_Managers
    participant Addresses as Network.Addresses
    participant Connections as Network.Connections
    participant Polls as Network.Polls
    participant Linux as Network.Linux
    Note over Client,Managers: Precondition: the Manager is open, the caller holds an owned Listener
    Client->>Managers: Connect with the address text and an owned Listener
    Managers->>Addresses: parse the address text
    alt text is not four octets, a colon and a port
        Addresses-->>Managers: not a valid address
        Managers-->>Client: invalid address with code 0
    else no free slot
        Addresses-->>Managers: IPv4 address and port
        Managers->>Managers: check that a slot is free, none is
        Managers-->>Client: resources exhausted with code 0
    else the kernel has no free descriptor
        Managers->>Connections: open a non-blocking connection
        Connections->>Linux: non-blocking socket
        Linux-->>Connections: failure with its code
        Connections-->>Managers: resources exhausted with the code
        Managers-->>Client: resources exhausted with the code
    else the kernel reports the connect failure at once
        Managers->>Connections: open a non-blocking connection
        Connections->>Linux: non-blocking socket and connect
        Linux-->>Connections: refused or unreachable with its code
        Connections->>Linux: close the descriptor
        Connections-->>Managers: Error kind and code
        Managers-->>Client: refused or unreachable with the code
    else the epoll watch limit is reached
        Managers->>Connections: open a non-blocking connection
        Connections->>Linux: non-blocking socket and connect
        Linux-->>Connections: connect in progress
        Managers->>Polls: register the descriptor for edge events
        Polls->>Linux: epoll add
        Linux-->>Polls: failure with its code
        Polls-->>Managers: resources exhausted with the code
        Managers->>Connections: abandon the connection
        Connections->>Linux: close the descriptor
        Managers-->>Client: resources exhausted with the code
    end
    Note over Client,Linux: Postcondition: the caller still holds the Listener, no slot is taken, no descriptor stays open, no callback was called inside Connect
```

**Critical flow 4: the kernel rejects the connection later (spec AC-03, AC-06, AC-17)**

```mermaid
sequenceDiagram
    actor Client as Application developer code
    participant Managers as Network.Generic_Managers
    participant Listener
    participant Connections as Network.Connections
    participant Polls as Network.Polls
    participant Linux as Network.Linux
    Note over Client,Managers: Precondition: Connect returned no error, the Listener is in a slot, the connect is in progress
    Client->>Managers: process events with the Context and a timeout
    Managers->>Polls: wait no longer than the timeout
    Polls->>Linux: epoll wait
    Linux-->>Polls: error and output ready for the slot
    Managers->>Connections: output edge
    Connections->>Linux: read the socket error status
    Linux-->>Connections: refused, unreachable or timed out with its code
    Connections->>Linux: remove from epoll, close the descriptor
    Connections-->>Managers: pending rejected with the Error kind and the code
    Managers->>Listener: rejected with the Error kind, the code and the Context
    Note over Managers,Listener: no connected, no Stream and no closed for this connection, rejected is its terminal event
    Managers->>Managers: free the Listener and the slot
    Managers-->>Client: no pending events left, return
```

**Critical flow 5: the Listener closes its Stream inside a callback (spec AC-06, AC-08a, AC-16)**

```mermaid
sequenceDiagram
    participant Managers as Network.Generic_Managers
    participant Listener
    participant Connections as Network.Connections
    participant Linux as Network.Linux
    Note over Managers,Connections: Precondition: a connected Stream, one of its callbacks (for example can read) is running
    Managers->>Listener: can read with the Stream and the Context
    alt close input
        Listener->>Connections: close input
        Connections->>Linux: shutdown for reading
        Connections->>Connections: mark input close requested, the input direction stays open
        Connections-->>Listener: returns at once, without waiting for the peer
        opt the Listener reads in the same callback
            Listener->>Connections: read
            Connections->>Linux: receive
            Linux-->>Connections: bytes, or zero when nothing remains
            Connections-->>Listener: number of bytes read
            Note over Listener,Connections: the first zero-byte read after close input sets pending input closed
        end
        Listener-->>Managers: callback returns
        opt no input closed is pending yet
            Managers->>Connections: set pending can read without asking the kernel
        end
        loop while input closed is not pending and can read is pending
            Note over Managers,Linux: can read is set after the callback that called close input, by the readiness the read shutdown itself reports (ADR-0007), and by later arrivals of data
            Managers->>Listener: can read
            Listener->>Connections: read until a read returns zero bytes, or stop early
            Note over Listener,Connections: the first zero-byte read sets pending input closed, without error or with the Error kind of a failure
        end
        alt a read returned zero bytes
            Managers->>Listener: input closed, without error or with the Error kind of a failure
        else the Listener stopped before a read returned zero bytes
            Note over Managers,Listener: no input closed, the next arrival of data brings can read again, otherwise the connection stays open until Shutdown (spec AC-08a, AC-18)
        end
    else close output
        Listener->>Connections: close output
        Connections->>Linux: shutdown for writing
        Connections->>Connections: mark output closed, set pending output closed
        Connections-->>Listener: returns at once, without waiting for the peer
        Note over Listener,Connections: input still being read is not discarded
        Listener-->>Managers: callback returns
        Managers->>Listener: output closed, without error
        Note over Managers,Listener: input closed comes later, when a read returns zero bytes after the peer ends its output or the connection fails
    else close both directions
        Listener->>Connections: close
        Connections->>Linux: shutdown for reading and writing
        Connections->>Connections: mark both closed, discard unread data, set both pending end events
        Connections-->>Listener: returns at once, without waiting for the peer
        Listener-->>Managers: callback returns
        Managers->>Listener: input closed and output closed, without error and without any further can read
    end
    Note over Listener,Connections: close output and close report the closed direction at once (the postcondition of the operation), after close input the Stream reports input open until input closed is delivered, no callback runs inside an operation
    opt both directions are now closed, each end event delivered at most once
        Connections->>Linux: discard received data, remove from epoll, close the descriptor
        Managers->>Listener: closed, the last event
        Managers->>Managers: free the Listener and the slot
    end
    Note over Managers,Listener: Postcondition: no can read after input closed, no can write after output closed, closed comes whether or not the peer has ended its output, and after close input a Listener that neither reads until zero nor calls close may get no closed until Shutdown (spec AC-08a, AC-18)
```

**Critical flow 6: event processing with a timeout, without re-entrant callbacks (spec AC-11, AC-16, AC-17)**

```mermaid
sequenceDiagram
    actor Client as Application developer code
    participant Managers as Network.Generic_Managers
    participant Listener as Listener of any slot
    participant Connections as Network.Connections
    participant Polls as Network.Polls
    participant Linux as Network.Linux
    Note over Client,Managers: Precondition: the Manager is open, the call is made outside any callback, Timeout is in 0.0 .. Maximum_Timeout
    Client->>Managers: process events with the Context and Timeout
    alt some slot already has pending events
        Managers->>Polls: wait with a zero timeout
    else no pending events
        Managers->>Polls: wait no longer than Timeout, zero means do not wait
    end
    Polls->>Linux: one epoll wait
    alt the wait returns
        Linux-->>Polls: edge events for some slots, or none when the timeout expires
        Managers->>Connections: turn the edges into readiness and pending flags per slot
    else a signal interrupts the wait (EINTR)
        Linux-->>Polls: failure with EINTR, before any event or the timeout
        Note over Managers,Linux: treated as a wait with no kernel events, the call may return before Timeout. EBADF, EINVAL and EFAULT cannot occur while the Manager is open, the trusted contract still allows them and they take this branch too
    end
    loop while any slot has pending events
        Managers->>Listener: next pending event of one slot, with its Stream and the Context
        Listener->>Connections: read, write or close
        Connections-->>Listener: returns at once
        Note over Listener,Connections: the operation only changes state and sets pending flags, no other callback runs until this one returns
        Listener-->>Managers: callback returns, its changes to the Context kept
    end
    Managers-->>Client: no pending events left, return
    Note over Client,Managers: Postcondition: the Context carries every change made by the callbacks, kernel events that arrived during the callbacks wait for the next call, the call waits no longer than Timeout and may return earlier
```

**Critical flow 7: Shutdown with connecting and connected connections (spec AC-06, AC-18, N3)**

```mermaid
sequenceDiagram
    actor Client as Application developer code
    participant Managers as Network.Generic_Managers
    participant Listener as Listener of each slot
    participant Connections as Network.Connections
    participant Polls as Network.Polls
    participant Linux as Network.Linux
    Note over Client,Managers: Precondition: the Manager is open, Shutdown is called outside any callback
    Client->>Managers: Shutdown with the Context
    loop for each used slot
        alt the connection is still connecting
            Managers->>Connections: abandon the connect
            Connections->>Linux: remove from epoll, close the descriptor
            Managers->>Listener: rejected with Error kind other and code 0
        else the connection is connected
            Managers->>Connections: close both directions
            Connections->>Linux: discard received data, remove from epoll, close the descriptor
            Managers->>Listener: input closed without error, unless already delivered
            Managers->>Listener: output closed without error, unless already delivered
            Managers->>Listener: closed, the last event
        end
        Note over Managers,Listener: pending readiness events of the slot are not delivered, operations inside these callbacks only set flags
        Managers->>Managers: free the Listener and the slot
    end
    Managers->>Polls: close the epoll set
    Polls->>Linux: close the epoll descriptor
    Managers-->>Client: the Manager is closed and may be opened again
    Note over Client,Linux: Postcondition: every Listener released, no descriptor of this Manager open, including the epoll descriptor
```

**Critical flow 8: Initialize opens the Manager or fails (ADR-0006, spec AC-17, N3)**

```mermaid
sequenceDiagram
    actor Client as Application developer code
    participant Managers as Network.Generic_Managers
    participant Polls as Network.Polls
    participant Linux as Network.Linux
    Note over Client,Managers: Precondition: the Manager is closed (new, or after Shutdown) and holds no Listener
    Client->>Managers: Initialize
    Managers->>Polls: create the epoll set
    Polls->>Linux: epoll create
    alt the kernel creates the epoll set
        Linux-->>Polls: the epoll descriptor
        Polls-->>Managers: no error
        Managers->>Managers: mark every slot free, the Manager is open
        Managers-->>Client: no error, Is_Open is true
    else the kernel refuses (descriptor limit of the process or the system, or no memory)
        Linux-->>Polls: failure with its code
        Polls-->>Managers: Error kind of the code, resources exhausted for those codes
        Managers-->>Client: that Error kind with the code, Is_Open is false
        Note over Client,Managers: Connect, event processing and Shutdown require an open Manager, so client code that calls them after this failure does not prove, the client may call Initialize again
    end
    Note over Client,Linux: Postcondition: no Listener is held and no callback was called, after a failure no descriptor of this Manager is open
```

**Coverage of spec user stories and acceptance criteria:**

| Spec item | Shown in |
|---|---|
| US-01 | flows 1, 3, 4 |
| US-02 | flows 1, 5, 6 |
| US-03 | flows 1, 2, 5, 7 |
| US-04 | flows 2, 3, 4 (Error kinds with codes); AC-09, AC-10 below |
| US-05 | flow 6 (every flow passes the Context to callbacks) |
| US-06 | N/A, not a runtime flow: proof of the example client (AC-13) |
| US-07 | N/A, not a runtime flow: proof of the library (AC-14) |
| US-08 | flow 1 is the AC-15 scenario |
| AC-01 | flow 1 |
| AC-02 | flow 3, branch «text is not four octets, a colon and a port» |
| AC-02b | flow 3, branches «no free slot», «no free descriptor», «connect failure at once» (unreachable), «epoll watch limit» |
| AC-03 | flow 3, branch «connect failure at once» (refused), and flow 4 (rejected) |
| AC-04 | flow 1 (partial write), flow 2 (zero bytes on a reset) |
| AC-05 | flow 1 (read loop until zero bytes) |
| AC-06 | flows 2, 5, 7 |
| AC-07 | flow 2 |
| AC-08 | flow 1 |
| AC-08a | flow 5 |
| AC-09 | N/A, not a runtime flow: shown by the proof report; the code to Error kind mapping, «other» included, is an expression function (§8) |
| AC-10 | N/A, not a runtime flow: `Description` is a pure function (§8) |
| AC-11 | flow 6 |
| AC-13 | N/A, not a runtime flow: proof report of the example client |
| AC-14 | N/A, not a runtime flow: proof report of the library and review of the trusted-contract list |
| AC-15 | flow 1 |
| AC-16 | flows 5, 6 |
| AC-17 | flows 3, 6 (and 1) |
| AC-18 | flow 7 |
| Initialize failure (ADR-0006; `contracts/public-api.md` OQ-2) | flow 8 |

**Notes from the `sequences` stage (2026-12-12), flagged for later stages:**

- Participants are the §5 module names, as in flows 1 and 2, instead of the generic participant vocabulary of the `sequences` template — owner decision, because a library's runtime view is about which module does what.
- Order inside Connect (owner decision): find a free slot, open the socket and start the connect, register the descriptor in `epoll`, and only then move the Listener into the slot. Every step that can fail comes before the move, so a failing Connect never has to hand the Listener back (spec AC-02b). Flow 1 was redrawn to this order. Candidate for the §8 «Error handling» row.
- Shutdown delivers only terminal and end events: pending can read and can write are dropped and unread data is discarded (flow 7, owner-accepted). A client that wants every byte waits for input closed before calling Shutdown. Candidate for the §8 «Manager lifecycle» row.
- Flow 8 (2026-12-12, owner-accepted) adds the failing Initialize that ADR-0006 describes; it resolves OQ-2 of `contracts/public-api.md`. Flow 6 had a `;` in a note that broke Mermaid parsing; it was replaced by a full stop, the text is otherwise unchanged.
- No flow persists data: the library has no data store, so there is nothing for `data-model` to index.

## 7. Deployment view

<!-- 🎯 Why: the TOPOLOGY DevOps must know without reading the deploy charts — how many replicas,
     where the background worker lives, AT WHAT NUMBERS we scale.
     📋 Write: 2–3 sentences on topology + monitoring + concrete threshold numbers.
     📌 e.g. «500 authors → partition by quarter» (not «we'll think about scale later»).
     🎯 N/A allowed for XS/S that reuses an existing deployment unit with no change.
     Deployment-diagram scaffold → templates/deployment.md. -->

The library has no runtime deployment of its own: an Application developer's crate depends on `network` through Alire and links it as a static library into one single-threaded process (one Manager per event loop). The delivery path that matters is the CI pipeline: one GitHub Actions workflow runs on every push and pull request on an Ubuntu runner, with a `gnatprove` installed by the workflow itself (§2), in this order:

1. `alr build` of the library.
2. `gnatprove` at the Silver level over every library unit and `Network.Proof_Instantiation` (spec N1, N6).
3. `gnatprove` over the testsuite's example client and its instantiation (spec AC-13).
4. A scan that fails if `SPARK_Mode => Off` appears anywhere except the body of `Network.Linux` (spec N2).
5. `alr -C testsuite run` — scenarios for AC-15, N3 (1000 connect/close cycles mixing graceful close, peer reset and refused connect, counted after Initialize) and N4 (16 MiB from the client and 1 MiB from the peer, with at least one partial or zero-byte write observed).
6. The AC-15 scenario repeated 100 times (spec N5).

The workflow file itself is a task for the `tasks` stage.

**Monitoring:**
- Proof report: `gnatprove.out` summary (unproved checks, units analysed) kept as a CI artifact.
- Tool version: the toolchain and `gnatprove` are pinned (§2), and `gnatprove --version` is printed into the CI log, so a proof difference between CI and the maintainer's machine can be traced (§11).
- Proof wall-clock time recorded by CI for trend only; the maintainer's run is the reference for the limit (spec N6).

**Scaling thresholds:**
- Connections per Manager are bounded by the Manager's capacity discriminant, chosen by the Application developer; beyond it Connect returns "resources exhausted" with code 0 (ADR-0001).
- Descriptors per Manager: one `epoll` descriptor while the Manager is open, plus one per open connection (ADR-0006).
- Memory held by the library per read is bounded by the array the Application developer passes (spec §6.1).

## 8. Crosscutting concepts

<!-- 🎯 Why: CROSS-CUTTING PATTERNS spanning several modules: logging, errors, authorization, ID
     strategy, events, caching. ⭐ The second-densest section. A pattern inside one module is NOT
     here; a project-wide convention belongs in the convention file.
     📋 Write: a table — concept / convention / where defined. One row per concept.
     📌 e.g. «sortable time-based IDs generated in the app layer» as a default from the convention file. -->

| Concept | Convention | Where defined |
|---|---|---|
| Error handling | No exception in library or client code. Every failure is an Error kind value with the operating-system code; the Error kinds are the closed set of spec AC-09; `Network.Errors.Description` returns a fixed, non-empty English text. Initialize returns "resources exhausted" if the kernel refuses the `epoll` set. Connect returns at once "invalid address" (code 0), "resources exhausted" (a full slot table with code 0, or the kernel's code), or the Error kind of a connect failure the kernel reports at once; in every such case the caller keeps the Listener, the socket (if one was created) is closed and no slot is taken: a slot is taken only after the kernel's connect is in progress or done. Later failures arrive with rejected or with the end events. Read and Write return only a byte count; a zero is deliberately ambiguous and its cause arrives with the end event (spec AC-04, AC-05). Events caused by Shutdown: rejected carries "other" with code 0; end events carry no error | spec AC-02, AC-02b, AC-03, AC-09, AC-10, AC-18; §6; ADR-0003 |
| Operating-system codes to Error kinds | refused ← `ECONNREFUSED`; unreachable ← `ENETUNREACH`, `EHOSTUNREACH`, `ENETDOWN`, `EHOSTDOWN`; timed out ← `ETIMEDOUT`; reset ← `ECONNRESET`, `EPIPE`, `ECONNABORTED`; resources exhausted ← `EMFILE`, `ENFILE`, `ENOBUFS`, `ENOMEM`, `ENOSPC` (an `epoll` watch limit hit by Connect); invalid address only from the address parser (code 0); other ← every other code, kept as is. The mapping is an expression function in the SPARK specification of `Network.Linux` over named numbers from `System.OS_Constants`, plus local named numbers for `ENFILE` (23) and `ENOSPC` (28), which `System.OS_Constants` does not define (values from Linux `errno.h`); so it is analysed | spec AC-09; ADR-0003 |
| Manager lifecycle | Initialize → Connect and event processing → `Shutdown (Manager, Context)`, which passes the Context to every callback it causes, as event processing does; every operation except Initialize requires `Is_Open (Manager)`, Initialize requires the Manager closed; after Shutdown the Manager is closed and may be opened again. Callbacks cannot call the Manager (they receive only the Stream and the Context). SPARK has no finalization, so a Manager that is never shut down keeps its descriptors until the process exits | ADR-0006; spec AC-17, AC-18 |
| Event processing | `Process_Events (Manager, Context, Timeout)` with `Timeout : Duration` and a precondition `Timeout in 0.0 .. Maximum_Timeout`; if any slot already has pending events the wait uses a zero timeout; one `epoll_wait` per call (a failed wait, in practice `EINTR` after a signal, counts as a wait with no kernel events, so the call may return before `Timeout`), then pending events are delivered one at a time until none remain, including events caused by operations inside callbacks. Can read and can write come at least once per transition to ready and may come with nothing ready, with no upper bound on their number; the delivery loop only clears readiness events, so each call ends | spec AC-16, AC-17; ADR-0004 |
| Close operations | Close input calls `shutdown` for reading and marks the slot "input close requested"; it discards nothing: the input direction stays open, data received before or after the call stays readable, and the first zero-byte read after the call sets pending input closed; after the callback that called close input returns with no input closed pending, the library sets pending can read itself, without a kernel call, so that a read can end the input. Close output calls `shutdown` for writing and does not discard input still being read. Close calls both and discards unread data, with input closed and output closed and no further can read. The end events follow after the running callback returns. Once both directions are closed the library removes the descriptor from `epoll` (`EPOLL_CTL_DEL`, so that the watch cannot outlive the descriptor when another one refers to the socket), discards data already received by reading it (at most 256 KiB, so that `close` sends no reset that would make the peer lose data it has not read yet), and closes it, in one trusted call (`Network.Linux.Close_Socket`) | spec AC-06, AC-08, AC-08a; ADR-0007 |
| Kernel I/O calls | Sockets are non-blocking and close-on-exec (`socket` with `SOCK_NONBLOCK | SOCK_CLOEXEC`), so that a child process inherits no socket; the `struct epoll_event` layout is that of x86-64, and the trusted body rejects any other target at compile time; `send` uses `MSG_NOSIGNAL`, so a write to a reset connection returns `EPIPE` instead of raising `SIGPIPE` | ADR-0003 |
| Stream state stability | An external cause (reset, error, end of input) changes a Stream's closed state only between callbacks, right before the matching end event; the Listener's own close output or close is the only change during a callback; close input changes no closed state until input closed is delivered | §6; ADR-0007 |
| Ownership | A Listener is moved into the Manager by a successful Connect; a Listener type holds its state by value (no owning access components); the application never stores a Stream | ADR-0001, ADR-0002 |
| Waking a connection | N/A in v1 — reads and writes happen only inside callbacks, and there is no request to deliver can read or can write again (ADR-0005 deprecated, §11 accepted debt) | ADR-0005 |
| Global state | The Context is the only global path: Listener primitives and trusted kernel calls have `Global => null`; the library declares no library-level variables | ADR-0003, spec US-05 |
| Proof conventions | `SPARK_Mode => On` in every unit except the body of `Network.Linux`; Silver level with no proof-justification annotations and no flow-analysis errors or warnings; `gnatprove` settings in `network.gpr`; `Pre'Class` / `Post'Class` on dispatching primitives; only Context-dependent code inside the generic package; the dedicated proof instantiation; the CI scan for `SPARK_Mode => Off` | spec N1, N6; ADR-0003, §5, §7 |
| Containers | v1: one bounded array of slot records (Listener and connection state together), no container; a `sparklib` or library-own container may come later; no `Ada.Containers`, no Indefinite containers | spec §1; §2 |
| Memory bounds | The library never buffers more than the array the application passes; Manager memory is fixed by its capacity | spec §6.1; ADR-0001 |
| Logging and observability | N/A — the library does not log; the application logs through `Description` and its own Context | — |
| Authentication and authorisation | N/A — the library has no roles or permissions; checking that Listener code respects ownership and touches no global state is left to the Application developer | spec §6.1 |
| Internationalisation | N/A — descriptions are fixed English texts | — |
| Naming and style | Ada 2022, no abbreviations, `gnatformat`, SPDX headers | `AGENTS.md` |

## 9. Architecture decisions

<!-- 🎯 Why: the REVERSE INDEX onto the adr/ folder. `ls adr/` gives the files; §9 gives the
     semantics — why they exist, which SAD section they attach to, what status.
     📋 Write: a 4-column table, one row per ADR. Mixed status is fine.
     📌 e.g. «0001 | Store content as a table of typed blocks | Accepted | §4». -->

| # | Title | Status | Section |
|---|---|---|---|
| 0001 | Move Listeners into a bounded slot array owned by the Manager | Accepted | §4 |
| 0002 | Pass Streams to Listeners as a class-wide interface | Accepted | §4 |
| 0003 | Bind the kernel through one trusted package with direct libc imports | Accepted (amended 2026-12-12) | §4 |
| 0004 | Deliver edge-triggered readiness through pending flags per slot | Accepted | §4 |
| 0005 | Wake a connection for reading or writing by its connection identifier | Deprecated (2026-12-12: no wake-up in v1) | §8 |
| 0006 | Open and shut down the Manager explicitly | Accepted | §4 |
| 0007 | Shut down reading on close input and deliver can read until a read returns zero | Accepted | §8 |

ADR files live under `docs/features/network-spark/adr/NNNN-*.md`.

## 10. Quality requirements

<!-- 🎯 Why: the QUALITY TREE — take a goal from §1 and break it into concrete leaves: tests,
     metrics, configs, drills. ⭐ Without §10, §1 is a manifesto. With §10 each declaration maps
     to something PROVABLE.
     📋 Write: per §1 goal — When / Then / How-verify. Numbers from spec §6 NFR VERBATIM (don't
     round ≤250ms to ≤300ms — that's a critic F6 hit).
     📌 e.g. «p95 ≤ 500 ms on a block update, verified by a 100 req/s load test». -->

Each top-3 goal from §1 expanded into a full scenario, plus proof time:

**QG-1. Honest proof**
- **When:** the Library maintainer (or CI) runs the proof over every non-generic library unit and over `Network.Proof_Instantiation`.
- **Then:** 0 unproved checks at the Silver level in every non-generic library unit and in the dedicated proof instantiation of every generic library unit; no proof-justification annotations (no check is marked as false positive or intentional) and no flow-analysis errors or warnings (spec N1); 100% of trusted contracts in one list; only operating-system call bindings with trusted contracts are excluded from SPARK analysis, and every such unit is named in that list; all Manager and polling logic is analysed (spec N2); no trusted contract promises success of an operating-system call that its Linux manual page says can fail (spec AC-14).
- **How verify:** CI steps 2 and 4 (§7) — the `gnatprove.out` summary, a scan for `pragma Annotate` with `GNATprove` justifications, and the scan for `SPARK_Mode => Off` outside the body of `Network.Linux`; review of each `Network.Linux` subprogram against its Linux manual page before merge.

**QG-2. Exactly one terminal event, no leak**
- **When:** the testsuite runs 1000 connect/close cycles on loopback, a loopback peer resets a connected Stream, and the Manager is shut down with open and connecting connections.
- **Then:** after 1000 connect/close cycles on loopback, the process's open-descriptor count equals the count before the cycles; the cycles mix graceful close, peer reset and refused connect, and the Manager exists before the first count (spec N3); on reset the Listener receives input closed and output closed, each carrying "reset" and the operating-system code, and then closed, once each, and no open descriptor or Manager registration remains (spec AC-07); after Shutdown every Listener is released and no open descriptor, including the `epoll` descriptor, remains (spec AC-18).
- **How verify:** testsuite scenarios that count the entries of `/proc/self/fd` after Initialize and after the cycles, and again after Shutdown against the count before Initialize; a reset scenario using a peer that closes with a zero linger time; a refused-connect scenario that accepts either outcome of spec AC-03; CI step 5.

**QG-3. Faithful event delivery under real I/O**
- **When:** a payload larger than the socket buffer is exchanged with a loopback peer, and the AC-15 scenario is repeated.
- **Then:** a 16 MiB payload (larger than the default send-buffer maximum) is written from the client to the peer intact and a 1 MiB payload is read from the peer intact, with at least one partial or zero-byte write observed (spec N4); the end-to-end scenario (AC-15) passes 100 consecutive runs (spec N5).
- **How verify:** testsuite scenario comparing the bytes received with the bytes sent in each direction, with a loopback peer that sets a small receive buffer and does not read at first, and fails if no partial or zero-byte write was seen; CI step 6 repeats AC-15 100 times and fails on the first failure.

**QG-4. Proof time**
- **When:** the full proof of the library runs.
- **Then:** full proof of the library ≤ 10 minutes on the maintainer's machine, with the gnatprove settings stored in the project file (spec N6).
- **How verify:** wall-clock time of the maintainer's run is the reference; CI records its own time for trend only, together with `gnatprove --version` (§7).

## 11. Risks and technical debt

<!-- 🎯 Why: ⭐ collects EVERYTHING that can break — not only the technical. Without §11 risks get
     discussed at standups and lost; debt lives only in the head of whoever accepted it.
     📋 Write: a risk/debt table — severity — mitigation — owner. Accepted debt in its own block.
     📌 The first risk is often a product risk, not a technical one. That's normal. -->

<!-- Severity literals: Low / Medium / High for regular risks; "Open question" for rows created by
     a Save-as-OQ resolution during the Socratic walk (see references/socratic.md). -->

| Risk / debt | Severity | Mitigation | Owner |
|---|---|---|---|
| Vacuous Silver: a trusted contract in `Network.Linux` hides a failure the kernel can report | High | Contracts allow every documented failure (ADR-0003); each subprogram cites its manual page and its assumptions, including `Global => null`; review before merge; CI scan for units outside analysis (QG-1) | Max Reznik |
| A bookkeeping bug in the pending can read and can write flags of edge-triggered readiness stalls a Listener silently | Medium | Per-slot state machine proved (ADR-0004); AC-05 and N4 scenarios; AC-15 repeated 100 times in CI | Max Reznik |
| Spec AC-04 and N4 need an observed partial or zero-byte write, but Linux grows loopback socket buffers automatically and may accept a whole 1 MiB payload at once | Medium | The test peer sets a small receive buffer and does not read at first (QG-3); if a partial write is still not observed, add a send-buffer setting to the library, which needs a spec change. Occurred at `implement` (2026-12-12): Linux accepted 1 MiB at once; the owner chose a 16 MiB upload, larger than the default send-buffer maximum (spec N4), over a send-buffer setting | Max Reznik |
| `System.OS_Constants` is GNAT-internal and may change between GNAT versions; the `sockaddr_in` layout and the C profiles of the imported libc functions are written by hand | Medium | Used only in `Network.Linux` (`System.OS_Constants` also in its specification for the errno mapping, ADR-0003); the body checks the record size against `SIZEOF_sockaddr_in`; CI builds with a fresh toolchain on every push and runs the loopback scenarios | Max Reznik |
| The maintainer's machine and CI may prove differently or at different speeds | Low | CI pins the toolchain and `gnatprove` to the maintainer's versions (§2) and prints `gnatprove --version`; the maintainer's machine stays the reference for N6 (§7) | Max Reznik |
| Data that arrives after both directions are closed makes Linux answer the peer with a reset, which can discard bytes still waiting in the send buffer | Low | The library discards data already received right before closing the descriptor (§8 Close operations); Listeners that need every byte delivered close output first and wait for input closed | Max Reznik |
| gnatprove FSF 16.2 fails («ill-formed JSON file … for data representation») on tagged records with components declared inside a generic package | Low | Keep such types outside the generic (§5); report upstream if it blocks | Max Reznik |
| Code ported from the MIT-licensed prototype must carry this crate's licence | Low | Relicense on porting (sole author), SPDX headers checked by REUSE (§2) | Max Reznik |

**Accepted debt (acceptable in v1, plan to fix later):**
- Owning Listener values and the connection (Stream) state live in a plain bounded array of slot records; v1 uses no container (spec §1, §2, ADR-0001).
- Stream layers are chosen at compile time only; a Listener cannot own another Listener through an access value (ADR-0002).
- No in-memory stream implementation in v1 (ADR-0002).
- No way to wake a connection: a Listener that returns from can write without writing, or stops reading before a read returns zero bytes, is not promised a further event for that direction until the kernel reports a new transition to ready (extra readiness events may come but are not guaranteed, spec US-02); a proxy between two connections cannot be written in v1 (ADR-0005 deprecated, owner decision 2026-12-12; spec §2 does not guarantee progress).
- A Manager that is never shut down keeps its descriptors until the process exits; SPARK has no finalization (ADR-0006).
- After close input, a Listener that neither reads until a read returns zero nor calls close may never receive closed; its connection and Listener are released only by Shutdown (spec AC-08a, AC-18).

## 12. Glossary

<!-- 🎯 Why: ⭐ the DOMAIN GLOSSARY that ends arguments a year later («checkpoint — weekly or
     biweekly? quarter — calendar or fiscal?»).
     📋 Write: a term / meaning table. Business + technical terms mixed.
     📌 e.g. «Lesson | a unit inside a course made of blocks (text, video)». -->

Terms from [CONTEXT.md](../../../CONTEXT.md) used in this document: Application developer, Context, Error kind, Library maintainer, Listener, Manager, Silver, Stream, Trusted contract. Terms below marked *new* are not in CONTEXT.md yet — candidates for `/sdd:glossary`.

| Term | Meaning |
|---|---|
| Application developer | A person who writes code that uses the library: implements Listeners, defines the Context, drives the Manager (CONTEXT). |
| Context | The application-defined generic formal type passed through every call; the only way library and Listener code reach global state (CONTEXT). |
| Error kind | A value from a finite set of error categories, returned with the operating-system error code (CONTEXT). |
| Library maintainer | A person who develops and proves the library (CONTEXT). |
| Listener | An application object whose callbacks the Manager calls on connection and Stream events (CONTEXT). |
| Manager | The library object that owns connections, Streams and Listeners, waits for events and dispatches them (CONTEXT). |
| Silver | The SPARK proof level showing absence of runtime errors (CONTEXT). |
| Stream | One bidirectional byte connection to a remote peer; here a limited interface (CONTEXT; ADR-0002). |
| Trusted contract | A contract on an operating-system call that the proof assumes (CONTEXT). |
| Slot *(new)* | One entry of the Manager's bounded array: an owned Listener, its connection state, readiness and pending-event flags (ADR-0001, ADR-0004). |
| Open Manager *(new)* | A Manager between a successful Initialize and Shutdown; every operation except Initialize requires it (ADR-0006). |
| Input close requested *(new)* | The slot state after close input: the input direction is still open and readable, and can read keeps coming, until the first zero-byte read sets input closed, without error or with the Error kind of a failure (ADR-0007). |
| Pending event *(new)* | A flag in a slot saying an event is due for delivery after the running callback returns (ADR-0004). |
| Proof instantiation *(new)* | `Network.Proof_Instantiation`, the library's own instantiation of the generic package with an arbitrary Context (spec US-07, §5). |
| Trusted-contract list *(new)* | The specification of `Network.Linux`, which holds every trusted contract (ADR-0003). |
