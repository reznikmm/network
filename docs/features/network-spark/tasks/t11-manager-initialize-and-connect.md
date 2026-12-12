---
id: T11
title: "Declare the Listener interface and the Manager with Initialize and Connect, plus the proof instantiation"
layer: "app"
deps: ["T1", "T2", "T7", "T8"]
blocks: ["T12"]
acs: ["AC-02", "AC-02b"]
files_hint: ["source/network-generic_managers.ads", "source/network-generic_managers.adb", "source/network-proof_instantiation.ads", "testsuite/src/test_managers.ads", "testsuite/src/test_managers.adb"]
owner: "Max Reznik"
estimate: "M"
context_budget: "M"
status: "done"
step: "COMMIT"
---

<!-- The governing rule of this file: **inline the slice the task actually needs, name where it came
from, and keep the link as the fallback for when the slice turns out not to be enough.** A task is
self-contained: it carries its own context instead of sending the executing agent off to reconstruct it.

Every inlined chunk ends with a one-line **provenance signature**:
`<file> §<section>, <identifier>, verbatim|abridged` — e.g. `spec.md §5, AC-02, verbatim`,
`data-model.md §Entities, table order, abridged`. Never «see the spec».

**Inline budget.** Exactly what THIS task needs: only its own acceptance criteria, only the
data-model fields and endpoints it touches. Cut a long chunk to the essential, mark it `abridged`,
and link the full text. `context_budget` in the frontmatter carries the measured number, and an `L`
either gets split or gets its `# justified:` reason on that line — the `tasks` skill checks both.

**Divergence risk.** An inline is a snapshot taken at breakdown time; upstream can move after it.
The source always wins — which is exactly why every chunk carries a signature pointing at where the
truth lives.

**To the executing agent:** work from what is inlined here. If a slice is insufficient, ambiguous,
or contradicts the code in front of you, open the named file for the full text and follow that.
Do not invent the missing part. -->

# T11 — Declare the Listener interface and the Manager with Initialize and Connect, plus the proof instantiation

## Place in the sequence

- **Blocked by:** T1 — Error kinds, T2 — address parser, T7 — Network.Polls, T8 — open and abandon · **Blocks:** T12 — Process_Events · **Wave:** 5.
- **Lane:** shares `source/network-generic_managers.*` and `testsuite/src/test_managers.*` with T12 and T13 — serialized (T11 → T12 → T13).

## Why (user story)

> **As an** Application developer
> **I want** to start an outgoing connection to a textual numeric IPv4 address and port and learn the outcome (connected or rejected) as an event on my Listener
> **So that** Connect returns without waiting for the connection to complete or be rejected, and no call raises an exception
>
> — `spec.md §4, US-01, verbatim` · full text: [spec.md](../spec.md)

This task delivers the public entry points up to a successful Connect; event delivery is T12.

## Inlined context

> The Application developer allocates a Listener and passes the owning access value `in out` to Connect, which leaves it `null` on success (on any Error kind returned by Connect the Application developer keeps it […]); the Manager keeps it in a slot of a bounded array (capacity is the Manager's discriminant) next to the connection state, and deallocates it after rejected or closed. A full table makes Connect return "resources exhausted".
>
> — `sad.md §4, choice 1, abridged` · full text: [sad.md](../sad.md)

> `Initialize` creates the `epoll` set and returns "resources exhausted" if the kernel refuses; Connect, event processing and Shutdown require an open Manager (`Is_Open`)
>
> — `sad.md §4, choice 5, abridged` · full text: [sad.md](../sad.md)

> Order inside Connect (owner decision): find a free slot, open the socket and start the connect, register the descriptor in `epoll`, and only then move the Listener into the slot. Every step that can fail comes before the move, so a failing Connect never has to hand the Listener back (spec AC-02b).
>
> — `sad.md §6, notes from the sequences stage, verbatim` · full text: [sad.md](../sad.md)

Write the spec of `Network.Generic_Managers` **verbatim** from [public-api.md §5](../contracts/public-api.md) (generic formal `Context (<>) is limited private`; `Listener` limited interface with seven abstract callbacks, `Global => null`, their `Pre'Class`; `Listener_Access`; `Free` declared after the primitives; `Manager (Capacity : Positive)` with `Preelaborable_Initialization`; `Is_Open`; `Holds_Listeners`; `Open_Manager` subtype; `Maximum_Timeout`; `Initialize`; `Connect`). Key contracts:

> `Initialize`: `Pre => not Is_Open (Self) and not Holds_Listeners (Self) and not Error'Constrained`, `Post => Is_Open (Self) = not Error.Is_Error and not Holds_Listeners (Self)`
> `Connect (Self : in out Open_Manager; Address : String; Listener : in out Listener_Access; Error : out Optional_Error)`: `Pre => Listener /= null and not Error'Constrained`, `Post => (if Error.Is_Error then Listener /= null else Listener = null) and (if Error.Is_Error and then Error.Value.Kind = Network.Errors.Invalid_Address then Error.Value.Code = 0)`
> Private children are declared `private package`; `Network.Generic_Managers` reaches them through `private with` in its specification and `with` in its body
>
> — `contracts/public-api.md §2, §5, abridged` · full text: [public-api.md](../contracts/public-api.md)

> ```ada
> package Network.Proof_Instantiation with SPARK_Mode is
>    pragma Preelaborate;
>    type Arbitrary_Context is limited private;
> private
>    type Arbitrary_Context is null record;
>    package Managers is new Network.Generic_Managers (Arbitrary_Context);
> end Network.Proof_Instantiation;
> ```
>
> — `contracts/public-api.md §6, verbatim` · full text: [public-api.md](../contracts/public-api.md)

> **Hard rule:** only Context-dependent code inside the generic package; the dedicated proof instantiation […] gnatprove FSF 16.2 fails («ill-formed JSON file … for data representation») on tagged records with components declared inside a generic package — keep such types outside the generic
>
> — `sad.md §8 Proof conventions + §11, abridged` · full text: [sad.md](../sad.md)

**Fallback:** insufficient or contradicted by the code → read the named file in full
([public-api.md](../contracts/public-api.md) · [sad.md](../sad.md) · [ADR-0001](../adr/0001-move-listeners-into-a-bounded-slot-array.md) · [ADR-0006](../adr/0006-open-and-shut-down-the-manager-explicitly.md)). Do not guess.

## Data delta

No DB changes.

## API contract

- `Initialize` → `No_Error`, open; or the kind of the kernel's code (`Resources_Exhausted` for `EMFILE`/`ENFILE`/`ENOMEM`) with the code, not open, no descriptor open.
- `Connect` outcomes in check order: invalid address (code 0, kept) · no free slot (`Resources_Exhausted`, code 0, kept) · no free descriptor (`Resources_Exhausted` + code, kept) · connect failure at once (kind + code, kept) · watch limit (`Resources_Exhausted` + code, kept) · in progress (`No_Error`, moved in, `null`).

— `contracts/public-api.md §8, Outcomes per operation, abridged` · full text: [public-api.md](../contracts/public-api.md)

## Acceptance criteria

### AC-02 — error

> **Given** an Application developer has a Manager and a Listener
> **When** the Application developer calls Connect with text that is not a numeric IPv4 address with a port (a host name such as "localhost:80", an out-of-range octet such as "300.1.1.1:80", a missing port such as "127.0.0.1", a port outside 1..65535 such as "127.0.0.1:0", an octet with a leading zero such as "127.0.0.01:80", or any surrounding or inner whitespace); the accepted form is exactly four decimal octets 0..255 without leading zeros, separated by dots, then a colon and a decimal port 1..65535 without leading zeros
> **Then** Connect returns the Error kind "invalid address" with operating-system code 0 at once, no connection is attempted, the Listener is not handed to the Manager (the Application developer still holds it), and the Listener receives no event
>
> — `spec.md §5, AC-02, verbatim` · full text: [spec.md](../spec.md)

### AC-02b — error (no free resources)

> **Given** the Manager has no free slot for a new connection, or the operating system has no free descriptor
> **When** the Application developer calls Connect with a valid address
> **Then** Connect returns the Error kind "resources exhausted" at once (with the operating-system error code when the operating system reported it), the Listener is not handed to the Manager, and the Listener receives no event; besides "invalid address" and "resources exhausted", Connect itself returns only the Error kind of a connect failure the operating system reports at once (for example "unreachable" when there is no route), with the same effect: the Listener stays with the Application developer and receives no event; every connect failure the operating system reports later arrives as rejected
>
> — `spec.md §5, AC-02b, verbatim` · full text: [spec.md](../spec.md)

## Checklist

- [ ] Spec of `Network.Generic_Managers` up to `Connect`, verbatim from the contract; private part: slot record (`Listener_Access` + `Network.Connections.Connection` + used flag), slot array `1 .. Capacity`, poll set, poll event buffer — `source/network-generic_managers.ads`
- [ ] Bodies: `Is_Open`, `Holds_Listeners`, `Initialize` (create poll set, mark slots free), `Connect` in the order above (parse → free slot → `Connections.Open` → `Polls.Register`, on failure `Connections.Abandon` → move the Listener in) — `source/network-generic_managers.adb`
- [ ] `Network.Proof_Instantiation` verbatim — `source/network-proof_instantiation.ads`
- [ ] Tests with a test Context and a recording Listener: Initialize then `Is_Open`; each AC-02 text → `Invalid_Address`, code 0, Listener still non-null and no callback recorded; Capacity 1, one Connect to the T6 peer, a second Connect → `Resources_Exhausted`, code 0 — `testsuite/src/test_managers.ads/.adb`

## Edge cases

| Case | Behaviour |
|---|---|
| Connect with every slot used | `Resources_Exhausted`, code 0, before any socket |
| `Polls.Register` fails | connection abandoned (descriptor closed), `Resources_Exhausted` + code, Listener kept |
| `Initialize` refused by the kernel | not open, no descriptor of this Manager open, may be called again |
| a client calls `Connect` before `Initialize` | not provable (`Open_Manager` predicate) |

## Definition of Done

- [ ] `Test_Managers` Initialize/Connect cases pass in `alr -C testsuite/ run`
- [ ] `gnatprove` proves `Network.Generic_Managers` through `Network.Proof_Instantiation` with 0 unproved checks and no flow warning
- [ ] every unit stays `Pure`/`Preelaborate` as in `contracts/public-api.md §2`; `alr build` clean; `gnatformat` leaves no diff
