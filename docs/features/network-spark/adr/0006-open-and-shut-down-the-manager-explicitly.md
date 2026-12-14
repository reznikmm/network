---
status: Accepted
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-12"
feature_size: "S"
ticket: "network-spark"
---

# 0006 — Open and shut down the Manager explicitly

- **Status:** Accepted
- **Date:** 2026-12-12
- **Deciders:** Max Reznik (Library maintainer), with Claude during the design reconciliation after clarify

## Context

The Manager waits for kernel events through an `epoll` set, which is itself a descriptor. Clarify added Shutdown (spec AC-18: no open descriptor remains, including the Manager's own polling descriptor), event processing with a timeout (AC-17), and a descriptor-leak measurement in which the Manager exists before the first count (N3). Creating the `epoll` set can fail (`epoll_create1` reports `EMFILE`, `ENFILE` or `ENOMEM`; see the errno mapping in SAD §8), and every failure must reach the application as an Error kind (spec §2). SPARK has no finalization, so the library cannot close the set automatically when the Manager goes out of scope.

## Decision drivers

- SAD §1 QG-2 exactly one terminal event, no leak (spec AC-18, N3).
- Spec §2: every failure reaches the application as an Error kind value.
- Spec AC-17: event processing waits no longer than the timeout; design inference (not in the spec): the same should hold when no connection is open.
- SAD §1 QG-1: simple, provable preconditions in the Application developer's code.

## Considered options

1. **Explicit Initialize** — `Initialize (Manager, Error)` creates the `epoll` set and returns "resources exhausted" on failure; every other operation requires `Is_Open (Manager)`; Shutdown closes everything and leaves the Manager closed.
2. **Create the set lazily on first use** — the first Connect or event processing creates the `epoll` set; no extra call for the Application developer.

## Decision outcome

**Chosen:** Option 1. The owner first chose option 2, then returned to option 1 once it was clear that lazy creation inside event processing needs an Error output that AC-17 does not have (otherwise a failure is lost and a client loop with no connections spins without waiting), and that N3 would need a warm-up cycle before the first count. With option 1 the only call that can fail to create the set is Initialize, event processing keeps its AC-17 signature, and the N3 count starts right after Initialize.

Rules:
- Initialize requires a closed Manager; Connect, event processing and Shutdown require `Is_Open (Manager)`, so Connect after Shutdown fails the proof of the Application developer's code.
- `Shutdown (Manager, Context)` passes the Context to every callback it causes (spec US-05) and delivers the AC-18 events (rejected with "other" and code 0 for connecting connections; outstanding end events without error, then closed, for connected Streams), releases every Listener, closes every descriptor and the `epoll` set, and leaves the Manager closed; it may be opened again.
- Callbacks cannot call the Manager: they receive only the Stream and the Context, and the Context is a generic formal type fixed before the Manager type exists, so it cannot hold a Manager.

## Consequences

**Positive**
- One place reports a failure to create the `epoll` set; event processing has no error output.
- `Is_Open` makes misuse (Connect before Initialize or after Shutdown) a proof failure in client code, not a run-time error.
- N3 and AC-18 can be measured exactly: descriptor count after Initialize, and after Shutdown against the count before Initialize.

**Negative**
- One more call in every client.
- A Manager that is never shut down keeps its descriptors until the process exits (SAD §11 accepted debt).

**Neutral**
- Initialize could later take options (for example an `epoll` size hint) without changing the other operations.

## Links

- Spec: [[../spec.md]] §2, AC-17, AC-18, N3
- SAD: [[../sad.md]] §4, §7, §8, §10, §11
- Related ADR: [[0001-move-listeners-into-a-bounded-slot-array]], [[0004-deliver-edge-triggered-readiness-through-pending-flags-per-slot]]
