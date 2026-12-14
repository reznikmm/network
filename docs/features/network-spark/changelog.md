# Changelog — network-spark

## network-spark — an asynchronous TCP client library in SPARK, proved at Silver

**What:** The `network` crate now has its first working slice: an Application developer can open
an outgoing TCP connection to a numeric IPv4 peer on Linux, write to it, read from it until the
peer ends its output, and close it, with every outcome delivered as an event to the developer's
Listener. No call raises an exception: every failure arrives as an Error kind value
(`invalid address`, `refused`, `unreachable`, `timed out`, `reset`, `resources exhausted`,
`other`) together with the operating-system code. The whole library, the internal epoll core
included, is written in SPARK and proved at the Silver level with zero unproved and zero
justified checks; only the operating-system bindings are outside the analysis, and their
specification is the one trusted-contract list (`source/network-linux.ads`). A client written
against the library can be proved at Silver too: the example client in the testsuite is.

**Why:** Ada code that uses the socket package shipped with the compiler must expect an
exception from most setup and I/O calls, and none of it can be proved; no proved, asynchronous,
operating-system-socket library for Ada was found ([spec](spec.md) §1, §2). The key decisions:

- Listeners live in a bounded array of slots owned by the Manager; Connect moves the Listener
  into it, so there are no references to released connections and no `sparklib` dependency in v1
  ([ADR-0001](adr/0001-move-listeners-into-a-bounded-slot-array.md)).
- Callbacks receive the Stream as a class-wide interface and the application Context as a
  parameter, so Listener code has `Global => null` and the Context is the only path to global
  state ([ADR-0002](adr/0002-pass-streams-to-listeners-as-a-class-wide-interface.md)).
- The kernel is bound through one package with direct libc imports; its specification lists
  every trusted contract and never promises success of a call that its manual page says can fail
  ([ADR-0003](adr/0003-bind-the-kernel-through-one-trusted-package-with-direct-libc-imports.md)).
- Edge-triggered epoll readiness is kept as pending flags per slot, so a Listener cannot be
  stalled by a missed notification and no callback runs inside another
  ([ADR-0004](adr/0004-deliver-edge-triggered-readiness-through-pending-flags-per-slot.md),
  [ADR-0005](adr/0005-wake-a-connection-by-connection-id.md)).
- The Manager is opened and shut down explicitly; Shutdown ends every connection and releases
  every Listener and descriptor ([ADR-0006](adr/0006-open-and-shut-down-the-manager-explicitly.md)).
- Close input does not discard received data: the Listener reads until a read returns zero, and
  only then receives input closed
  ([ADR-0007](adr/0007-shut-down-reading-on-close-input-and-deliver-can-read-until-a-read-returns-zero.md)).

**How to use:** Instantiate `Network.Generic_Managers` with your Context type, derive a Listener
from `Listener` and override its seven callbacks (`Connected`, `Rejected`, `Can_Read`,
`Can_Write`, `Input_Closed`, `Output_Closed`, `Closed`), then:

```ada
package Managers is new Network.Generic_Managers (My_Context);

Manager  : Managers.Manager (Capacity => 16);
Listener : Managers.Listener_Access := new My_Listener;
Error    : Network.Errors.Optional_Error;

Managers.Initialize (Manager, Error);
Managers.Connect (Manager, "127.0.0.1:7000", Listener, Error);
--  Without error the Manager owns the Listener (Listener = null)

while not Context.Done loop
   Managers.Process_Events (Manager, Context, Timeout => 0.1);
end loop;

Managers.Shutdown (Manager, Context);
```

Inside the callbacks, `Stream.Write`, `Stream.Read`, `Stream.Close_Input`, `Stream.Close_Output`
and `Stream.Close` return at once. The full contract is in
[contracts/public-api.md](contracts/public-api.md); a complete, proved client is
`testsuite/src/example_clients.adb`.

**Operational notes:**
- Migration: none — a new library, no data.
- Feature flag / config: none. The proof switches are stored in package `Prove` of
  `network.gpr`. CI pins alr 2.1.1, `gnat_native` 16.1.0, `gprbuild` 26.0.1 and `gnatprove`
  16.2.0, and fails on any unproved check, flow warning, proof annotation, `pragma Assume`,
  `pragma Warnings (Off)` outside the `System.OS_Constants` pair, or a unit without SPARK_Mode
  other than the binding body (`scripts/check-proof-annotations.sh`).
- Limits of v1: Linux and epoll only; outgoing connections only (no server side); numeric IPv4
  only (no IPv6, no host names); no connect timeout (a connect ends when the operating system
  gives up); Silver, not Gold; API not stable and not published to the crate index.
- Rollback: revert the merge; nothing outside the crate depends on it yet.

**Acceptance criteria delivered:** AC-01, AC-02, AC-02b, AC-03, AC-04, AC-05, AC-06, AC-07,
AC-08a, AC-08, AC-09, AC-10, AC-11, AC-13, AC-14, AC-15, AC-16, AC-17, AC-18 — connect without
blocking or exceptions, writes and reads that never wait, every failure as an Error kind, exactly
one terminal event per connection with no leaked descriptor or registration, a provable client,
and an honest, listed trusted boundary; NFRs N1–N6 (proof completeness, trusted boundary, no
descriptor leak over 1000 cycles, 16 MiB / 1 MiB payloads, 100 stable end-to-end runs, proof
time within 10 minutes).
