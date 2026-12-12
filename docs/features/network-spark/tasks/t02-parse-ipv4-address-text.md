---
id: T2
title: "Parse the \"a.b.c.d:port\" address text in Network.Addresses"
layer: "domain"
deps: []
blocks: ["T4", "T11"]
acs: ["AC-02"]
files_hint: ["source/network-addresses.ads", "source/network-addresses.adb", "testsuite/src/network-address_tests.ads", "testsuite/src/network-address_tests.adb"]
owner: "Max Reznik"
estimate: "S"
context_budget: "S"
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

# T2 — Parse the "a.b.c.d:port" address text in Network.Addresses

## Place in the sequence

- **Blocked by:** — · **Blocks:** T4 — Bind socket calls and map errno in Network.Linux (its connect takes the parsed address), T11 — Manager: Listener, slots, Initialize, Connect · **Wave:** 1 (pure parsing, no dependency).
- **Lane:** own lane.

## Why (user story)

> **As an** Application developer
> **I want** to start an outgoing connection to a textual numeric IPv4 address and port and learn the outcome (connected or rejected) as an event on my Listener
> **So that** Connect returns without waiting for the connection to complete or be rejected, and no call raises an exception
>
> — `spec.md §4, US-01, verbatim` · full text: [spec.md](../spec.md)

This task delivers the parser Connect runs first; a rejected text never reaches the kernel.

## Inlined context

> `Network.Addresses` | **private** child, `Preelaborate` | parsing of `"a.b.c.d:port"`
>
> **`Connect` address grammar (spec AC-02).** Exactly four decimal octets `0..255` without leading zeros, separated by `.`, then `:` and a decimal port `1..65535` without leading zeros; no whitespace anywhere. Anything else returns `Invalid_Address` with code 0 before any socket is created.
>
> — `contracts/public-api.md §2 Units row + §5 Rules, abridged` · full text: [public-api.md](../contracts/public-api.md)

> **Hard rule:** Don't introduce extra (sub-)type conversions, like Integer to Natural. · Don't use abbreviations.
>
> — `AGENTS.md, Ground Rules, abridged` · full text: [AGENTS.md](../../../../AGENTS.md)

Test placement: a private child of `Network` can be named only by descendants of `Network`, so the test lives in a public child `Network.Address_Tests` of the testsuite whose **body** `with`s `Network.Addresses`.

**Fallback:** insufficient or contradicted by the code → read the named file in full
([spec.md](../spec.md) · [public-api.md](../contracts/public-api.md)). Do not guess.

## Data delta

No DB changes.

## API contract

Internal — no API surface (`private package Network.Addresses`; the observable result is `Connect`'s `Invalid_Address`, wired in T11).

## Acceptance criteria

### AC-02 — error

> **Given** an Application developer has a Manager and a Listener
> **When** the Application developer calls Connect with text that is not a numeric IPv4 address with a port (a host name such as "localhost:80", an out-of-range octet such as "300.1.1.1:80", a missing port such as "127.0.0.1", a port outside 1..65535 such as "127.0.0.1:0", an octet with a leading zero such as "127.0.0.01:80", or any surrounding or inner whitespace); the accepted form is exactly four decimal octets 0..255 without leading zeros, separated by dots, then a colon and a decimal port 1..65535 without leading zeros
> **Then** Connect returns the Error kind "invalid address" with operating-system code 0 at once, no connection is attempted, the Listener is not handed to the Manager (the Application developer still holds it), and the Listener receives no event
>
> — `spec.md §5, AC-02, verbatim` · full text: [spec.md](../spec.md)

This task covers the grammar half (which texts are invalid); the Connect half is T11.

## Checklist

- [ ] Declare `private package Network.Addresses` (`Preelaborate`, `SPARK_Mode`) with an IPv4 address type (four octets `0 .. 255`), a port type `1 .. 65535`, and `procedure Parse (Text : String; Value : out Address; Valid : out Boolean)` (or equivalent) with `Global => null` — `source/network-addresses.ads`
- [ ] Implement the parser without `Integer'Value` (no exceptions) and without overflow: accumulate digits with a bound check — `source/network-addresses.adb`
- [ ] Table-driven test of valid and invalid texts — `testsuite/src/network-address_tests.ads/.adb`; register in `testsuite/src/testsuite.adb`

## Edge cases

| Case | Behaviour |
|---|---|
| `"localhost:80"`, `"300.1.1.1:80"`, `"127.0.0.1"`, `"127.0.0.1:0"`, `"127.0.0.01:80"`, `" 127.0.0.1:80"`, `"127.0.0.1 :80"` | not valid |
| `"127.0.0.1:65536"`, `"1.2.3:80"`, `"1.2.3.4.5:80"`, `"1..2.3:80"`, `"1.2.3.4:080"`, `""`, a 10 000-digit port | not valid, no overflow |
| `"0.0.0.0:1"`, `"255.255.255.255:65535"`, `"127.0.0.1:8080"` | valid, octets and port decoded exactly |
| `Text'First` not 1 (a slice) | parsed the same as the equivalent 1-based string |

## Definition of Done

- [ ] `Network.Address_Tests` passes every row above in `alr -C testsuite/ run`
- [ ] `gnatprove` proves `Network.Addresses` with 0 unproved checks and no flow warning
- [ ] every Hard Rule inlined above still holds
- [ ] `alr build` clean; `gnatformat` leaves no diff
