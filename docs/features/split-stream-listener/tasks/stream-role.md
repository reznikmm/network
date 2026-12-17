---
id: "T14"
title: "Check the five stream primitives in isolation"
layer: "tests"
deps: []
acs: ["AC-01", "AC-09"]
dod: "The protocol.ads compile check accepts the extension without transport types and each omission fails on the intended override."
files_hint: ["testsuite/compile/stream_role/"]
status: "done"
blocks: ["T19"]
owner: "TBD lead"
estimate: "2h"
context_budget: "M"
step: "COMMIT"
---

# T14 — Check the five stream primitives in isolation

## Place in the sequence

- **Blocked by** None
- **Blocks** T19 — Check twelve required callbacks and three typed boundaries
- **Wave 1** Independent within this wave.

## Why (user story)

> **As an** Application developer
> **I want** to implement a Stream_Listener with only readiness and closure events
> **So that** a protocol can process bytes without transport dependencies.
>
> — `spec.md §4, US-01, verbatim` · [Full text](../spec.md)

Keep the existing Message extension and add five negative fixtures, each omitting a different stream primitive.

## Inlined context

> The revised public contract supersedes the inheritance and diagnostic lookup decisions in the idea brief and resolves its §8 question. Server_Listener, Connection_Listener and Stream_Listener are independent interfaces. None inherits from another.
>
> — `spec.md §1, listener boundaries, abridged` · [Full text](../spec.md)

> Callback serialization · At most 1 active callback per Manager · Record peak callback depth across event processing and shutdown with multiple connections.
>
> — `spec.md §6, quality targets, abridged` · [Full text](../spec.md)

> Separate Generic_Listeners instances produce incompatible types · Medium · Share the instance between the protocol and its managers. Compile both examples and the proof client. · Library maintainer
>
> — `sad.md §11, risk mitigation, abridged` · [Full text](../sad.md)

> Generic_Listeners → Streams · Declare readiness and closure operations using the general Stream and Context.
>
> — `sad.md §5, boundary, abridged` · [Full text](../sad.md)

> Both origins enter this flow after Connected returns. The example shows failed input first. Either direction can end first. A clean direction skips its diagnostic. Each closure flag reflects only that direction.
>
> — `sad.md §6, dispatch, abridged` · [Full text](../sad.md)

> Choose option 2. Network.Generic_Listeners takes `type Context (<>) is limited private;`. Replace the formal type in Network.Generic_Managers with a formal package.
>
> — `adr/0004-pass-the-listener-instance-to-managers.md §Decision outcome, ADR-0004, verbatim` · [Full text](../adr/0004-pass-the-listener-instance-to-managers.md)

> Choose option 1. Generic_Listeners supplies Stream_Listener and Context under ADR-0004. Generic_Managers defines independent Server_Listener and Connection_Listener interfaces. Connect consumes its owner only on success. Accepted supplies a fresh connection listener. Connected supplies a separate fresh stream listener before stream events. Rejected ends an unsuccessful outgoing attempt without creating a stream listener.
>
> — `adr/0008-separate-listener-interfaces-and-own-two-objects-per-connection.md §Decision outcome, ADR-0008, verbatim` · [Full text](../adr/0008-separate-listener-interfaces-and-own-two-objects-per-connection.md)

If a slice is incomplete or conflicts with the code, read the linked source in full and follow it.

## Data delta

No DB changes.

> Stream_Listener · Can_Read and Can_Write receive Network.Streams.Stream'Class with the relevant direction open. Input_Closed and Output_Closed receive the stream with that direction closed and a Boolean Error flag. Closed takes no additional data.
>
> — `data-model.md §Entities, listener state, abridged` · [Full text](../data-model.md)

## API contract

> Stream_Listener · Can_Read (Stream) · Input ready, even after output ends. Stop at Input_Closed.
> Stream_Listener · Can_Write (Stream) · Output ready, even after input ends. Stop at Output_Closed.
> Stream_Listener · Input_Closed (Stream, Boolean) · False on clean input end, True after Input_Failed returns.
> Stream_Listener · Output_Closed (Stream, Boolean) · False on clean output end, True after Output_Failed returns.
> Stream_Listener · Closed · Last stream event, once after both closures.
>
> — `contracts/events.md §Established connection, callbacks, abridged` · [Full text](../contracts/events.md)

## Acceptance criteria

### AC-01

> **Given** an Application developer extending Stream_Listener with protocol events
> **When** the developer implements Can_Read, Can_Write, Input_Closed, Output_Closed and Closed
> **Then** the protocol needs no connection callbacks or transport error types. Only Input_Closed and Output_Closed take a Boolean Error flag. Closed still receives only the listener and Context.
>
> — `spec.md §5, AC-01, verbatim` · [Full text](../spec.md)

### AC-09

> **Given** three independent interfaces with no inheritance between them
> **When** the Library maintainer compiles a minimal implementation of each
> **Then** Server_Listener requires only Accepted and Accept_Failed. Connection_Listener requires only Connected, Rejected, Input_Failed, Output_Failed and Disconnected. Stream_Listener requires only the five callbacks in AC-01. Omitting any required callback prevents a concrete implementation from compiling. A stream-only listener cannot satisfy Connect or the result of Accepted, and a connection-only listener cannot satisfy the result of Connected.
>
> — `spec.md §5, AC-09, verbatim` · [Full text](../spec.md)

## Checklist

- [ ] Inspect `testsuite/compile/stream_role/`.
- [ ] Keep the existing Message extension and add five negative fixtures, each omitting a different stream primitive. Mark the expected diagnostic line in each fixture and compile each separately with -f -c -u. Compile it with only Generic_Listeners and Streams as network dependencies. Preserve the existing public stream profiles.
- [ ] Verify the outcome below and record any failing trace or compiler diagnostic.

## Edge cases

| Case | Behaviour |
|---|---|
| A stream override is missing | The compiler names the missing primitive. |

## Definition of Done

- [ ] The protocol.ads compile check accepts the extension without transport types and each omission fails on the intended override.
- [ ] Check the quoted constraints and compile touched units without new warnings.
- [ ] Run `alr exec -- gprbuild -q -P testsuite/compile/checks.gpr -c protocol.ads`.
