---
status: Draft
owner: "Max Reznik"
reviewers: ["Max Reznik"]
updated_at: "2026-12-11"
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
2. **No stalled or leaked connection** — every connection reaches exactly one terminal event and releases its descriptor and Manager registration (spec AC-06, AC-07, N3).
3. **Faithful event delivery under real I/O** — partial reads and writes, one readiness event per transition to ready, no re-entrant callbacks, stable against a real peer (spec AC-04, AC-05, AC-16, N4, N5).

When two options conflict in later sections, the higher goal wins. Proof time (spec N6) is tracked as a fourth scenario in §10.

**Stakeholders.**

| Role | Interest | Sign-off owner? |
|---|---|---|
| Library maintainer | Develops and proves the library; owns the trusted-contract list | Yes (SAD approval; also acts as Tech Lead) |
| Application developer | Writes Listeners, defines the Context, drives the Manager; proves own client code | No |

<!-- Decision overrides (¶4) — populated by the critic resolution loop, empty otherwise. -->

- Decision override: spec §1 constraint «formal containers from `sparklib` must hold the Listeners and Streams the Manager owns» is relaxed: v1 uses no `sparklib` container — each Listener and its connection (Stream) state live together in one slot record of the Manager's bounded array, and `sparklib` remains the choice for future containers whose elements contain no access values — rationale: the verification the spec asked for failed under gnatprove (see §2 Technical), and splitting the pointer-free connection state into a separate container would add a second structure to keep consistent; the owner accepts plain arrays until a container path is found (2026-12-11/12, §11 accepted debt).

## 2. Constraints

<!-- 🎯 Why: §4 strategy only works when §2 has fixed WHAT IS ALREADY FIXED — stack, versions,
     deadline, regulatory. This is an input, not an output.
     📋 Write: four blocks — Technical / Organisational / Conventions / Regulatory.
     📌 Pin versions («<datastore> 18», not «<datastore>»); «Q3 deadline — hard», not «ideally».
     Never N/A — every feature inherits at least Conventions + Technical. -->

**Technical.**
- Ada 2022 (`alire.toml`: `Ada_Version = "Ada2022"`), built with Alire (`alr`); crate `network` 0.1.0-dev, library project `network.gpr` (static by default).
- SPARK, proved at the Silver level with the `gnatprove` found on `PATH` (FSF 16.2 with Why3 1.8.2 and Alt-Ergo 2.6.5 on the Library maintainer's machine, 2026-12-11); the version is not pinned. There is no CI yet (only the `alr` test action in `alire.toml`); the planned GitHub Actions workflow (§7) will install its own `gnatprove` separately.
- `sparklib` formal containers for elements that contain no access values. Verified with gnatprove on 2026-12-11 (scratch sketch): `SPARK.Containers.Formal.Vectors` instantiated with an owning access-to-class-wide element is rejected («equality on access types» is not allowed in SPARK), and a record wrapping that access with a user-defined `"="` is rejected by the container's own `Copy_Element` instantiation check («"Item" is not writable»). A plain bounded array of records holding owning `Listener'Class` access values inside the Manager proved (13 of 13 checks, generic formal Context). Owning Listener values therefore live in plain arrays until a container path is found, and the connection state shares their slot record, so v1 uses no `sparklib` container (§1 ¶4, §11).
- Linux only: non-blocking BSD sockets, `epoll`, `errno`.
- Testsuite: separate crate `testsuite/` (`trendy_test`), pinned to the library by path.
- Architecture convention: none established yet (the crate is empty); package names from the read-only prototype (`Network.Managers`, `Network.Polls`, `Network.Streams`) are a reference, not a constraint.

**Organisational.**
- One person (Library maintainer), no deadline and no effort budget (spec §1).
- The API may change freely: v1 is an experiment with no external users and is not published to the crate index (spec §3).

**Conventions.**
- [`AGENTS.md`](../../../AGENTS.md): Ada 2022 syntax; no `null;` exception handlers; no extra subtype conversions; no Indefinite containers; no abbreviations in names; style enforced by `gnatformat`.
- The `AGENTS.md` note «use predefined Ada container packages» is superseded by `sparklib` (spec §1 traceability).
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
| Application developer | Person | Defines the Context, writes Listeners, instantiates the library, calls Connect and lets the Manager process events; runs the proof tool over own client code |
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

1. **The Manager owns every Listener by moving it in** — a Listener is a limited interface declared in the generic package over the Context, with `Global => null` primitives. The Application developer allocates a Listener and passes the owning access value `in out` to Connect, which leaves it `null`; the Manager keeps it in a slot of a bounded array (capacity is the Manager's discriminant) next to the connection state, and deallocates it after closed. A full table makes Connect return "resources exhausted". Chosen for QG-1 (shape already proved on a sketch, see §2) and QG-2 (one owner, one release point). A Listener type cannot hold owning access components (SPARK forbids them in tagged extensions), so a Listener keeps its own state by value. → [ADR-0001](adr/0001-move-listeners-into-a-bounded-slot-array.md)
2. **Streams reach Listeners as a class-wide interface** — `Stream` is a limited interface outside the generic; the library's TCP stream is one implementation, and every callback receives `Stream : in out Stream'Class`. This lets an Application developer compose layers (for example a base64 decoder that holds the inner Listener and an in-memory stream by value) and test Listeners without sockets; a decorator sketch proved (11 of 11 checks). → [ADR-0002](adr/0002-pass-streams-to-listeners-as-a-class-wide-interface.md)
3. **One trusted package binds the Linux kernel** — `Network.Linux` has a SPARK specification whose trusted contracts allow every failure the operating-system documentation lists, with `Global => null` and descriptors passed as parameters, so the Context stays the only global path; its body (`SPARK_Mode => Off`) is built on `GNAT.Sockets.Thin`, `GNAT.Sockets.Thin_Common` and `System.OS_Constants`, plus a direct import of `epoll_create1`, `epoll_ctl` and `epoll_wait`. The specification is the trusted-contract list (QG-1, spec N2, AC-14). → [ADR-0003](adr/0003-bind-the-kernel-through-one-trusted-package-on-gnat-sockets-thin.md)
4. **Edge-triggered readiness, delivered through pending flags per slot** — `epoll` runs with `EPOLLET`; each slot keeps readiness flags (cleared when a read or write reports "no data for now") and a set of pending events instead of a queue, so overflow is impossible by construction. Operations called inside a callback only change state and set flags; the Manager delivers pending events one at a time after the callback returns, in an order enforced by the connection state machine (QG-3; spec AC-05, AC-06, AC-16). → [ADR-0004](adr/0004-deliver-edge-triggered-readiness-through-pending-flags-per-slot.md)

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
├── network-errors.ads/.adb              Error kind values, operating-system code, Description
├── network-addresses.ads/.adb           parsing of "a.b.c.d:port" text into an IPv4 address and port
├── network-streams.ads                  Stream — limited interface (ADR-0002)
├── network-linux.ads/.adb               trusted kernel binding; the spec is the trusted-contract list,
│                                        the body is SPARK_Mode => Off (ADR-0003)
├── network-polls.ads/.adb               epoll set: register, wait, edge events per slot (ADR-0004)
├── network-connections.ads/.adb         TCP stream implementation and per-connection state machine:
│                                        readiness and pending-event flags, end-event order
├── network-generic_managers.ads/.adb    generic over Context: Listener interface, Manager (Capacity),
│                                        Connect, event processing, release (ADR-0001)
└── network-proof_instantiation.ads      dedicated proof instantiation with an arbitrary Context
testsuite/src/
├── example client                       Listener + instantiation, proved at Silver (spec AC-13)
├── loopback peer                        test peer on 127.0.0.1 (spec AC-15, N3, N4, N5)
└── scenarios                            trendy_test cases driving the example client
```

**C4 Container (L2):**

```mermaid
C4Container
    title network-spark — Containers

    Person(appdev, "Application developer")
    Person(maintainer, "Library maintainer")

    Container_Boundary(library, "network library (library-sdk)") {
        Container(managers, "Network.Generic_Managers", "SPARK, generic over Context", "Listener interface, Manager slots, Connect, event delivery")
        Container(connections, "Network.Connections", "SPARK", "TCP stream implementation, per-connection state machine")
        Container(polls, "Network.Polls", "SPARK", "epoll set, edge events per slot")
        Container(streams, "Network.Streams", "SPARK", "Stream interface")
        Container(values, "Network.Errors and Network.Addresses", "SPARK", "Error kinds, descriptions, IPv4 address parsing")
        Container(linux, "Network.Linux", "SPARK spec, body outside analysis", "Trusted contracts on kernel calls")
        Container(proof, "Network.Proof_Instantiation", "SPARK", "Proof instantiation with an arbitrary Context")
    }

    Container(testsuite, "testsuite crate", "Ada and SPARK, trendy_test", "Example client, loopback peer, scenarios")
    System_Ext(kernel, "Linux kernel", "Sockets, epoll, errno")
    System_Ext(peer, "Remote peer", "Untrusted TCP endpoint on IPv4")

    Rel(appdev, managers, "Instantiates with a Context, connects, processes events", "Ada API")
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

Participants are the §5 containers plus the Application developer's code: `Client` is the code that calls the Manager, `Listener` is the Application developer's Listener implementation. All callbacks are called only from the Manager's delivery loop (ADR-0004).

**Critical flow 1: connect, write, read until end, close (spec AC-01, AC-04, AC-05, AC-08, AC-15)**

```mermaid
sequenceDiagram
    actor Client as Application developer code
    participant Managers as Network.Generic_Managers
    participant Listener
    participant Connections as Network.Connections
    participant Polls as Network.Polls
    participant Linux as Network.Linux
    Client->>Managers: Connect with "127.0.0.1:port" and an owned Listener
    Managers->>Connections: open a connection in a free slot
    Connections->>Linux: non-blocking socket and connect
    Linux-->>Connections: connect in progress
    Managers->>Polls: register the slot for edge events
    Managers-->>Client: no error, Listener access is now null
    Client->>Managers: process events with the Context
    Managers->>Polls: wait
    Polls->>Linux: epoll wait
    Linux-->>Polls: output ready for the slot
    Managers->>Connections: output edge
    Connections->>Linux: read the socket error status
    Linux-->>Connections: no error
    Connections-->>Managers: pending connected and can write
    Managers->>Listener: connected with the Stream and the Context
    Managers->>Listener: can write
    Listener->>Connections: write the payload
    Connections->>Linux: send
    Linux-->>Connections: part of the bytes accepted
    Connections-->>Listener: count of bytes accepted
    Note over Listener,Connections: the rest waits for the next can write
    Linux-->>Polls: input ready, later the peer ends its output
    Managers->>Listener: can read
    loop until no data for now or end of input
        Listener->>Connections: read
        Connections->>Linux: receive
        Linux-->>Connections: bytes, no data for now, or end of input
        Connections-->>Listener: one of the three read outcomes
    end
    Managers->>Listener: input closed
    Listener->>Connections: close the output direction
    Connections->>Linux: shutdown for writing, then close the descriptor
    Managers->>Listener: output closed
    Managers->>Listener: closed, the last event
    Managers->>Polls: unregister the slot
    Managers->>Managers: free the Listener and the slot
```

**Critical flow 2: peer resets the connection (spec AC-07, AC-06)**

Rule: the closed state a Listener can observe on its Stream (`Is_Input_Closed`, `Is_Output_Closed`) never changes for an external cause while a callback is running; only the Manager changes it, between callbacks, right before delivering the matching end event. A precondition a Listener checked at the start of a callback therefore holds for the whole callback (no "can write, write, precondition failed"). The only change during a callback is the Listener's own close of a direction, which that operation's postcondition states. A read has no Error kind output: its outcome is one of four — bytes read, no data for now, end of input, or connection failed — and the Error kind with the operating-system code arrives with input closed. A write that finds a reset reports Error kind "reset" with the operating-system code and accepts nothing; the same kind and code arrive again with the end events.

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
        Connections->>Linux: send
        Linux-->>Connections: connection reset with its code
        Connections->>Linux: close the descriptor
        Connections-->>Listener: Error kind reset with the code, nothing written
        Note over Listener,Connections: the Stream still reports both directions open until the callback returns
        Listener-->>Managers: callback returns
    else reset found while waiting for events
        Managers->>Polls: wait
        Polls->>Linux: epoll wait
        Linux-->>Polls: error and hang-up for the slot
        Managers->>Connections: error edge
        Connections->>Linux: read the socket error status
        Linux-->>Connections: connection reset with its code
        Connections->>Linux: close the descriptor
    end
    Connections-->>Managers: pending input closed, output closed and closed with Error kind reset
    Managers->>Connections: mark input closed
    Managers->>Listener: input closed with reset and the code
    Managers->>Connections: mark output closed
    Managers->>Listener: output closed with reset and the code
    Managers->>Listener: closed with reset and the code
    Managers->>Polls: unregister the slot
    Managers->>Managers: free the Listener and the slot
```

The `sequences` stage adds flows for every remaining acceptance criterion (rejected connect, invalid address, resources exhausted, re-entrancy).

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
5. `alr -C testsuite run` — scenarios for AC-15, N3 (1000 connect/close cycles) and N4 (1 MiB each way).
6. The AC-15 scenario repeated 100 times (spec N5).

The workflow file itself is a task for the `tasks` stage.

**Monitoring:**
- Proof report: `gnatprove.out` summary (unproved checks, units analysed) kept as a CI artifact.
- Tool version: `gnatprove --version` printed into the CI log, so a proof difference between CI and the maintainer's machine can be traced (§11).
- Proof wall-clock time recorded by CI (spec N6).

**Scaling thresholds:**
- Connections per Manager are bounded by the Manager's capacity discriminant, chosen by the Application developer; beyond it Connect returns "resources exhausted" (ADR-0001).
- Memory held by the library per read is bounded by the array the Application developer passes (spec §6.1).

## 8. Crosscutting concepts

<!-- 🎯 Why: CROSS-CUTTING PATTERNS spanning several modules: logging, errors, authorization, ID
     strategy, events, caching. ⭐ The second-densest section. A pattern inside one module is NOT
     here; a project-wide convention belongs in the convention file.
     📋 Write: a table — concept / convention / where defined. One row per concept.
     📌 e.g. «sortable time-based IDs generated in the app layer» as a default from the convention file. -->

| Concept | Convention | Where defined |
|---|---|---|
| Error handling | No exception in library or client code. Every failure is an Error kind value with the operating-system code; `Network.Errors.Description` returns a fixed, non-empty English text; an unknown code becomes "other" with the code kept. Connect returns "invalid address" or "resources exhausted" at once; failures after Connect arrive with rejected or with the end events; Write returns an Error kind; Read reports "connection failed" as its fourth outcome without an Error kind (the kind and code arrive with input closed) | spec AC-02, AC-09, AC-10; §6; ADR-0003 |
| Stream state stability | An external cause (reset, error) changes a Stream's closed state only between callbacks, right before the matching end event; the Listener's own close of a direction is the only change during a callback | §6 |
| Ownership | A Listener is moved into the Manager by Connect; a Listener type holds its state by value (no owning access components); the application never stores a Stream | ADR-0001, ADR-0002 |
| Connection identity and wake-up | Connect returns a `Connection_Id` value (slot index and generation counter). Between event-processing calls the application calls `Request_Write` or `Request_Read` with it to get can write or can read again; a stale or closed identifier is a harmless request that reports it did nothing | ADR-0005 |
| Global state | The Context is the only global path: Listener primitives and trusted kernel calls have `Global => null`; the library declares no library-level variables | ADR-0003, spec US-05 |
| Proof conventions | `SPARK_Mode => On` in every unit except the body of `Network.Linux`; Silver level; `Pre'Class` / `Post'Class` on dispatching primitives; only Context-dependent code inside the generic package; the dedicated proof instantiation; the CI scan for `SPARK_Mode => Off` | ADR-0003, §5, §7 |
| Containers | v1: one bounded array of slot records (Listener and connection state together), no `sparklib` container; `sparklib` formal containers for any future container whose elements contain no access values; no `Ada.Containers`, no Indefinite containers | §2 |
| Memory bounds | The library never buffers more than the array the application passes; Manager memory is fixed by its capacity | spec §6.1; ADR-0001 |
| Logging and observability | N/A — the library does not log; the application logs through `Description` and its own Context | — |
| Authentication and authorisation | N/A — ownership is checked by the proof tool before run time | spec §6.1, AC-12 |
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
| 0003 | Bind the kernel through one trusted package built on GNAT.Sockets.Thin | Accepted | §4 |
| 0004 | Deliver edge-triggered readiness through pending flags per slot | Accepted | §4 |
| 0005 | Wake a connection for reading or writing by its connection identifier | Accepted | §8 |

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
- **Then:** 0 unproved checks at the Silver level in every non-generic library unit and in the dedicated proof instantiation of every generic library unit (spec N1); 100% of trusted contracts in one list; only operating-system call bindings with trusted contracts are excluded from SPARK analysis, and every such unit is named in that list; all Manager and polling logic is analysed (spec N2); no trusted contract promises success of a call its documentation says can fail (spec AC-14).
- **How verify:** CI steps 2 and 4 (§7) — the `gnatprove.out` summary and the scan for `SPARK_Mode => Off` outside the body of `Network.Linux`; review of each `Network.Linux` subprogram against its Linux manual page before merge.

**QG-2. No stalled or leaked connection**
- **When:** the testsuite runs 1000 connect/close cycles on loopback, and a loopback peer resets a connected Stream.
- **Then:** after 1000 connect/close cycles on loopback, the process's open-descriptor count equals the count before the cycles (spec N3); on reset the Listener receives input closed, output closed and closed once each and no open descriptor or Manager registration remains (spec AC-07).
- **How verify:** testsuite scenarios that count the entries of `/proc/self/fd` before and after, and a reset scenario using a peer that closes with a zero linger time; CI step 5.

**QG-3. Faithful event delivery under real I/O**
- **When:** a payload larger than the socket buffer is exchanged with a loopback peer, and the AC-15 scenario is repeated.
- **Then:** a 1 MiB payload (larger than the socket buffer) is transferred intact in each direction (spec N4); the end-to-end scenario (AC-15) passes 100 consecutive runs (spec N5).
- **How verify:** testsuite scenario comparing the bytes received with the bytes sent in each direction; CI step 6 repeats AC-15 100 times and fails on the first failure.

**QG-4. Proof time**
- **When:** the full proof of the library runs.
- **Then:** full proof of the library ≤ 10 minutes on the maintainer's machine (spec N6).
- **How verify:** wall-clock time recorded by CI (step 2) together with `gnatprove --version`; the maintainer's local run is the reference for the limit.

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
| Spec gap: no acceptance criterion yet for `Connection_Id`, `Request_Write` / `Request_Read` (ADR-0005), Write's Error kind output and Read's fourth outcome «connection failed» (§6; changes AC-05's three outcomes to four) | Medium | Run `/sdd:clarify network-spark` before `tasks` to add the criteria to the spec | Max Reznik |
| A bookkeeping bug in edge-triggered readiness flags stalls a Listener silently | Medium | Per-slot state machine proved (ADR-0004); AC-05 and N4 scenarios; AC-15 repeated 100 times in CI | Max Reznik |
| `GNAT.Sockets.Thin` and `System.OS_Constants` are GNAT-internal and may change between GNAT versions | Medium | Used only in the body of `Network.Linux` (ADR-0003); CI builds with a fresh toolchain on every push | Max Reznik |
| `gnatprove` is taken from `PATH` without a pinned version, so CI and the maintainer's machine may prove differently or at different speeds | Medium | CI prints `gnatprove --version`; the maintainer's machine is the reference for N6 (§2, §7) | Max Reznik |
| gnatprove FSF 16.2 fails («ill-formed JSON file … for data representation») on tagged records with components declared inside a generic package | Low | Keep such types outside the generic (§5); report upstream if it blocks | Max Reznik |
| Code ported from the MIT-licensed prototype must carry this crate's licence | Low | Relicense on porting (sole author), SPDX headers checked by REUSE (§2) | Max Reznik |

**Accepted debt (acceptable in v1, plan to fix later):**
- Owning Listener values and the connection (Stream) state live in a plain bounded array of slot records; v1 uses no `sparklib` container until one that accepts owning elements is found (§1 ¶4, §2, ADR-0001; owner decisions 2026-12-11 and 2026-12-12).
- Stream layers are chosen at compile time only; a Listener cannot own another Listener through an access value (ADR-0002).
- No in-memory stream implementation in v1 (ADR-0002).
- `Request_Write` / `Request_Read` work only between event-processing calls; a proxy wakes the other connection one loop turn later (ADR-0005).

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
| Connection identifier *(new)* | `Connection_Id`, the value Connect returns: slot index plus generation counter, used only to request events (ADR-0005). |
| Pending event *(new)* | A flag in a slot saying an event is due for delivery after the running callback returns (ADR-0004). |
| Proof instantiation *(new)* | `Network.Proof_Instantiation`, the library's own instantiation of the generic package with an arbitrary Context (spec US-07, §5). |
| Trusted-contract list *(new)* | The specification of `Network.Linux`, which holds every trusted contract (ADR-0003). |
