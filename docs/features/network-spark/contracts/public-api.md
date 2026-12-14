---
status: Draft
owner: "Max Reznik"
reviewers: ["Max Reznik"]
updated_at: "2026-12-12"
feature_size: "S"
target_surface: library-sdk
contract_version: "0.1.0-dev"
derived_from:
  - spec.md (US-01..US-08, AC-01..AC-18, N1..N6)
  - sad.md (§4, §5, §6 flows 1-8, §8)
  - adr/0001, adr/0002, adr/0003 (amended 2026-12-12), adr/0004, adr/0006, adr/0007
---

# Public API contract — network-spark

<!-- Derived, never hand-typed: spec.md §4/§5 + sad.md §4/§5/§6/§8 + Accepted ADRs → this file.
     Field-by-field origins and the drift checklist live in api-sync-report.md next to this file.
     No data-model.md: the library has no data store (sad.md §6 notes), so there is no schema to
     derive from; every type below traces to the spec, the SAD or an ADR. -->

## 1. Purpose

Ada code that talks to the network through the socket package shipped with the compiler must expect an exception from most calls and cannot be proved. This contract is the public Ada surface of `network` v1: an asynchronous TCP client for numeric IPv4 peers on Linux, written in SPARK and proved at Silver, that reports every failure as an Error kind value and delivers connection and Stream events to application Listeners, with the Context as the only path to application state (spec §1, §2).

The contract is the set of public library units below, their declarations and their SPARK contracts (`Pre`, `Post`, `Pre'Class`, `Post'Class`, `Global`). Everything else is internal and may change without notice.

**Legality check.** A sketch of the three public specifications in §3–§5, with stub bodies, a private `Network.Connections` reached through `private with`, the proof instantiation (§6) and the example client of §9 (all seven callbacks overridden), was run through `gnatprove` FSF 16.2.0 (Why3 1.8.2) at `--level=2` on 2026-12-12: 31 of 31 checks proved, no flow warning (33 of 33 after `Open_Manager` was introduced), including the absence of a memory leak for the owning Listener access in client code. After the `Close_Input` change (ADR-0007), `Network.Streams` and a client that calls `Close_Input` and then reads until a read returns zero bytes were proved again at `--level=2` (8 of 8 checks; the rest of the sketch is unchanged by it). A second sketch with the categorization of §2 (`Pure` and `Preelaborate` units, `Preelaborable_Initialization` on `Manager`, a `Preelaborate` `Network.Linux` with direct libc imports, `not Error'Constrained`) compiled with GNAT 16.1 and proved with no unproved check outside its stub `Read` body (2026-12-12). The sketch is not part of the repository.

## 2. Units

| Unit | Visibility | Contract role | Origin |
|---|---|---|---|
| `Network` | public | root package, `Pure` | sad.md §5 |
| `Network.Errors` | public, `Pure` | Error kinds, operating-system code, `Description` | spec US-04, AC-09, AC-10; sad.md §5, §8 |
| `Network.Streams` | public, `Pure` | `Stream` limited interface | ADR-0002; sad.md §5 |
| `Network.Generic_Managers` | public, generic over `Context`, `Preelaborate` | `Listener` interface, `Manager`, `Initialize`, `Connect`, `Process_Events`, `Shutdown` | ADR-0001, ADR-0004, ADR-0006; sad.md §5, §8 |
| `Network.Proof_Instantiation` | public (Library maintainer), `Preelaborate` | dedicated proof instantiation with an arbitrary Context | spec US-07, N1; sad.md §5 |
| `Network.Addresses` | **private** child, `Preelaborate` | parsing of `"a.b.c.d:port"` | sad.md §5 |
| `Network.Linux` | **private** child, `Preelaborate` | trusted kernel binding with direct libc imports; its specification is the trusted-contract list | ADR-0003 |
| `Network.Polls` | **private** child, `Preelaborate` | `epoll` set, edge events per slot | ADR-0004 |
| `Network.Connections` | **private** child, `Preelaborate` | TCP implementation of `Stream`, per-connection state machine | sad.md §5 |

Every unit is `Pure` or `Preelaborate`, so an Application developer can instantiate `Network.Generic_Managers` and declare a `Manager` in a preelaborated unit. This needs every unit the library depends on, bodies included, to be preelaborated: `Network.Linux` therefore imports libc directly and does not use `GNAT.Sockets.Thin`, which is not preelaborated (ADR-0003, amended 2026-12-12).

Private children are declared `private package`; `Network.Generic_Managers` reaches them through `private with` in its specification and `with` in its body (owner decision, `api` stage, 2026-12-12). Application developers cannot name them, so the trusted-contract list in `Network.Linux` stays reviewable without being part of the API.

## 3. `Network.Errors`

```ada
package Network.Errors with SPARK_Mode is
   pragma Pure;

   type Error_Kind is
     (Invalid_Address,
      Refused,
      Unreachable,
      Timed_Out,
      Reset,
      Resources_Exhausted,
      Other);
   --  The closed set of v1 (spec AC-09). Which operating-system codes map
   --  to which kind is fixed in sad.md §8 and implemented in Network.Linux.

   type Operating_System_Code is range 0 .. 2 ** 31 - 1;
   --  The errno value reported by the kernel, kept as is (also for Other).
   --  0 when the library itself detected the failure: Invalid_Address, a
   --  full slot table (Resources_Exhausted), Other caused by Shutdown.

   type Error is record
      Kind : Error_Kind;
      Code : Operating_System_Code;
   end record;

   type Optional_Error (Is_Error : Boolean := False) is record
      case Is_Error is
         when True =>
            Value : Error;

         when False =>
            null;
      end case;
   end record;
   --  The result of an operation that may succeed, and the cause carried by
   --  an end event (no error for a graceful end or a local close).

   No_Error : constant Optional_Error := (Is_Error => False);

   function Description (Kind : Error_Kind) return String
   with Post => Description'Result'Length > 0;
   --  A fixed, non-empty, human-readable English text (spec AC-10).

end Network.Errors;
```

Rules:

- `Error_Kind` has exactly the seven kinds of spec AC-09; "no error" is not a kind, it is `Optional_Error` with `Is_Error = False` (owner decision, `api` stage, 2026-12-12).
- An unrecognised operating-system code becomes `Other` with the code preserved (spec AC-09).
- **`Error'Constrained`.** `Initialize` and `Connect` require `not Error'Constrained`: an `Optional_Error` object declared with an explicit discriminant could not take the other variant, and the discriminant check of the assignment in the body could not be proved. Client code declares `Error : Network.Errors.Optional_Error;` without a discriminant, as in §9 (owner decision, `api` stage, 2026-12-12; sketch proved).
- `Description` never raises; it is proved at Silver like every other subprogram (spec AC-10). Proposed texts (informative, not part of the contract): "invalid address", "connection refused", "network or host unreachable", "connection timed out", "connection reset by peer", "resources exhausted", "other operating-system error".

## 4. `Network.Streams`

```ada
with Ada.Streams;

package Network.Streams with SPARK_Mode is
   pragma Pure;

   use type Ada.Streams.Stream_Element_Offset;

   type Stream is limited interface;
   --  One bidirectional byte connection to a remote peer (ADR-0002).

   function Is_Input_Closed (Self : Stream) return Boolean is abstract
   with Global => null;

   function Is_Output_Closed (Self : Stream) return Boolean is abstract
   with Global => null;

   procedure Read
     (Self : in out Stream;
      Data : in out Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset) is abstract
   with
     Global     => null,
     Pre'Class  =>
       not Self.Is_Input_Closed
       and then Data'Length > 0
       and then Data'First > Ada.Streams.Stream_Element_Offset'First,
     Post'Class =>
       (Last <= Data'Last
        and then (Last >= Data'First or else Last + 1 = Data'First))
       and not Self.Is_Input_Closed
       and Self.Is_Output_Closed = Self.Is_Output_Closed'Old;
   --  Copies the bytes already available into Data (Data'First .. Last)
   --  and returns at once. Last = Data'First - 1 (zero bytes) means no data
   --  for now, end of input, or a failed connection; the cause arrives later
   --  with input closed (spec AC-05). After Close_Input, the first read that
   --  returns zero bytes ends the input (spec AC-08a, ADR-0007).

   procedure Write
     (Self : in out Stream;
      Data : Ada.Streams.Stream_Element_Array;
      Last : out Ada.Streams.Stream_Element_Offset) is abstract
   with
     Global     => null,
     Pre'Class  =>
       not Self.Is_Output_Closed
       and then Data'Length > 0
       and then Data'First > Ada.Streams.Stream_Element_Offset'First,
     Post'Class =>
       (Last <= Data'Last
        and then (Last >= Data'First or else Last + 1 = Data'First))
       and not Self.Is_Output_Closed
       and Self.Is_Input_Closed = Self.Is_Input_Closed'Old;
   --  Hands Data (Data'First .. Last) to the kernel and returns at once,
   --  without waiting for room. Zero bytes means no room for now, output
   --  closed, or a failed connection; the cause arrives later with output
   --  closed (spec AC-04).

   procedure Close_Input (Self : in out Stream) is abstract
   with
     Global     => null,
     Post'Class =>
       Self.Is_Input_Closed = Self.Is_Input_Closed'Old
       and Self.Is_Output_Closed = Self.Is_Output_Closed'Old;
   --  Shuts down reading and discards nothing: the input stays open and
   --  readable until the Manager delivers input closed, which follows the
   --  first read that returns zero bytes (spec AC-08a, ADR-0007).

   procedure Close_Output (Self : in out Stream) is abstract
   with
     Global     => null,
     Post'Class =>
       Self.Is_Output_Closed
       and (Self.Is_Input_Closed = Self.Is_Input_Closed'Old);

   procedure Close (Self : in out Stream) is abstract
   with
     Global     => null,
     Post'Class => Self.Is_Input_Closed and Self.Is_Output_Closed;

end Network.Streams;
```

Rules:

- **State stability (sad.md §6, §8).** `Read` and `Write` never change the closed state of either direction: an external cause (end of input, reset, error) changes it only between callbacks, right before the matching end event. A `Pre'Class` checked at the start of a callback therefore holds for the whole callback; the only change during a callback is the Listener's own `Close_Output` or `Close`, which their `Post'Class` states. `Close_Input` changes no closed state: `Is_Input_Closed` stays false until the Manager delivers `Input_Closed` (ADR-0007).
- **Byte count only.** `Last` encodes the number of bytes (`Last - Data'First + 1`); the operation does not say why it moved zero bytes (spec AC-04, AC-05). A "try again" from the kernel changes nothing: can read and can write come again at the next transition to ready (ADR-0004).
- **`Data` of `Read` is `in out`**, not `out`: SPARK requires an `out` array to be fully initialised on return, while a read fills only `Data'First .. Last`.
- **`Data` of `Read` and `Write` is not empty** (`Pre'Class`): reading or writing zero bytes of a byte stream means nothing, and for a null array with `Data'Last < Data'First - 1` no `Last` could satisfy the `Post'Class` (owner decision, `implement` stage T3, 2026-12-12). An empty datagram is a concern of a future datagram interface, not of `Stream`.
- **`Post'Class` is written without `Data'First - 1`**: a class-wide postcondition must be well-defined without its `Pre'Class` (an overriding may weaken the precondition), and the subtraction cannot be proved free of overflow there.
- **Close operations return at once** without waiting for the peer; the end events follow after the running callback returns (spec AC-08a, sad.md flow 5). Calling a close operation on an already closed direction is allowed and changes nothing.
  - `Close_Input` shuts down reading and sets «input close requested» (sad.md §12). It discards nothing: data already received and data that arrives after the call stay readable, also inside the callback that called it. The first `Read` after the call that returns zero bytes, for any cause, ends the input: `Input_Closed` follows instead of a later `Can_Read`, with `No_Error`, or with the Error kind of a failure. Calling `Close_Input` again before that changes nothing (ADR-0007).
  - `Close_Output` shuts down writing; input still being read is not discarded; `Output_Closed` follows with `No_Error`.
  - `Close` shuts down both directions and discards unread data; `Input_Closed` and `Output_Closed` follow with `No_Error` and no further `Can_Read`.
- Memory: the library never buffers more than `Data` (spec §6.1).

## 5. `Network.Generic_Managers`

```ada
with Ada.Unchecked_Deallocation;

with Network.Errors;
with Network.Streams;

private with Network.Connections;

generic
   type Context (<>) is limited private;
   --  The Application developer's state; no formal subprograms (spec §1).
package Network.Generic_Managers with SPARK_Mode is
   pragma Preelaborate;

   use type Network.Errors.Error_Kind;
   use type Network.Errors.Operating_System_Code;

   ----------------
   --  Listener  --
   ----------------

   type Listener is limited interface;
   --  Every callback is abstract: a Listener overrides all seven (an
   --  overriding may be "is null"). Callbacks are called only from
   --  Process_Events and Shutdown, one at a time (spec AC-16, AC-17).

   type Listener_Access is access Listener'Class;
   --  Owning access: Connect moves it into the Manager (ADR-0001).

   procedure Connected
     (Self    : in out Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Generic_Managers.Context) is abstract
   with
     Global    => null,
     Pre'Class =>
       not Stream.Is_Input_Closed
       and not Stream.Is_Output_Closed;

   procedure Rejected
     (Self    : in out Listener;
      Error   : Network.Errors.Error;
      Context : in out Generic_Managers.Context) is abstract
   with Global => null;
   --  Terminal: no other event follows; the Manager then frees the Listener.

   procedure Can_Read
     (Self    : in out Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Generic_Managers.Context) is abstract
   with
     Global    => null,
     Pre'Class => not Stream.Is_Input_Closed;

   procedure Can_Write
     (Self    : in out Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Context : in out Generic_Managers.Context) is abstract
   with
     Global    => null,
     Pre'Class => not Stream.Is_Output_Closed;

   procedure Input_Closed
     (Self    : in out Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Network.Errors.Optional_Error;
      Context : in out Generic_Managers.Context) is abstract
   with
     Global    => null,
     Pre'Class => Stream.Is_Input_Closed;

   procedure Output_Closed
     (Self    : in out Listener;
      Stream  : in out Network.Streams.Stream'Class;
      Error   : Network.Errors.Optional_Error;
      Context : in out Generic_Managers.Context) is abstract
   with
     Global    => null,
     Pre'Class => Stream.Is_Output_Closed;

   procedure Closed
     (Self    : in out Listener;
      Context : in out Generic_Managers.Context) is abstract
   with Global => null;
   --  Terminal: the last event of a connected Stream; the Manager then
   --  frees the Listener.

   procedure Free is new
     Ada.Unchecked_Deallocation (Listener'Class, Listener_Access);
   --  For a Listener that Connect handed back with an error. Declared after
   --  every Listener primitive: the instantiation freezes Listener.

   ---------------
   --  Manager  --
   ---------------

   type Manager (Capacity : Positive) is limited private
   with Preelaborable_Initialization;
   --  Capacity is the number of slots, one per connection (ADR-0001).
   --  A new Manager is closed and holds no Listener. A Manager object may
   --  be declared in a preelaborated unit.

   function Is_Open (Self : Manager) return Boolean
   with Global => null;

   function Holds_Listeners (Self : Manager) return Boolean
   with Global => null;
   --  True while any slot owns a Listener. Lets client code prove that no
   --  Listener leaks when a Manager goes out of scope.

   subtype Open_Manager is Manager
   with Dynamic_Predicate => Is_Open (Open_Manager);
   --  A Manager between a successful Initialize and Shutdown. Operations
   --  that need an open Manager take this subtype, so the predicate is both
   --  their precondition and their postcondition on Self.

   Maximum_Timeout : constant Duration := 2_147_483.647;
   --  The largest wait epoll_wait accepts: (2 ** 31 - 1) milliseconds.

   procedure Initialize
     (Self  : in out Manager;
      Error : out Network.Errors.Optional_Error)
   with
     Global => null,
     Pre    =>
       not Is_Open (Self)
       and not Holds_Listeners (Self)
       and not Error'Constrained,
     Post   =>
       (Is_Open (Self) = not Error.Is_Error) and not Holds_Listeners (Self);
   --  Creates the epoll set (ADR-0006). On failure no descriptor of this
   --  Manager stays open and Initialize may be called again (sad.md flow 8).

   procedure Connect
     (Self     : in out Open_Manager;
      Address  : String;
      Listener : in out Listener_Access;
      Error    : out Network.Errors.Optional_Error)
   with
     Global => null,
     Pre    => Listener /= null and not Error'Constrained,
     Post   =>
       (if Error.Is_Error then Listener /= null else Listener = null)
       and (if Error.Is_Error
              and then Error.Value.Kind = Network.Errors.Invalid_Address
            then Error.Value.Code = 0);
   --  Starts a non-blocking connect to Address and returns at once. Without
   --  error, the Listener now belongs to the Manager (Listener = null) and
   --  later receives Connected or Rejected. With an error, the caller keeps
   --  the Listener, no slot is taken, no descriptor stays open, and the
   --  Listener receives no event (spec AC-02, AC-02b, AC-03).

   procedure Process_Events
     (Self    : in out Open_Manager;
      Context : in out Generic_Managers.Context;
      Timeout : Duration)
   with
     Global => null,
     Pre    => Timeout in 0.0 .. Maximum_Timeout;
   --  Waits once for kernel events, no longer than Timeout (zero: does not
   --  wait; also zero when an event is already pending), then delivers
   --  pending events one at a time until none remain (spec AC-17). May
   --  return before Timeout when a signal interrupts the wait.

   procedure Shutdown
     (Self    : in out Manager;
      Context : in out Generic_Managers.Context)
   with
     Global => null,
     Pre    => Is_Open (Self),
     Post   => not Is_Open (Self) and not Holds_Listeners (Self);
   --  Ends every connection, frees every Listener, closes every descriptor
   --  and the epoll set; the Manager may be opened again (spec AC-18).

private
   --  Slots of Network.Connections state and owned Listener_Access values
   --  (ADR-0001, ADR-0004). Not part of the contract, except that a default
   --  initialised Manager is closed and holds no Listener.
end Network.Generic_Managers;
```

Rules:

- **Ownership (ADR-0001).** The Application developer allocates a Listener (`new My_Listener'(...)`) and passes the owning access `in out` to `Connect`. Without error the access is `null` afterwards, so client code that touches a handed-over Listener fails its proof. With an error the caller still owns it and either retries or calls `Free`. The Manager frees a Listener right after its terminal callback (`Rejected` or `Closed`) returns.
- **`Open_Manager` instead of `Is_Open` in every contract.** A parameter of a subtype with a `Dynamic_Predicate` is checked on the way in and on the way out (`in out`), so `Connect` and `Process_Events` state «the Manager is open and stays open» once, in the parameter subtype. A client object of type `Manager` is passed to them after `Initialize`; the proof checks the predicate at the call. Bodies must repeat `Open_Manager` (full conformance). `Initialize` and `Shutdown` change the state and keep `Manager` with explicit `Pre`/`Post`. The `Modifies` aspect (SPARK Pro 27 / FSF 17) would be an alternative; the installed FSF 16.2 does not have it (`api` stage, 2026-12-12).
- **No access to the Manager from callbacks (ADR-0006).** Callbacks receive only `Self`, the Stream and the Context. `Context` is a generic formal fixed before `Manager` exists, so it cannot hold a Manager; `Process_Events` and `Shutdown` cannot be called re-entrantly.
- **`Global => null` everywhere (ADR-0003, spec US-05).** The Context is the only path to application state. An overriding callback inherits `Global => null` and must not read or write a global variable.
- **Every callback is abstract.** GNAT requires an overriding for every inherited null primitive of an interface that carries a `Pre'Class` (RM 6.1.1); the owner kept `limited interface` (ADR-0001) and made all seven abstract, so each Listener type declares all seven (owner decision, `api` stage, 2026-12-12).
- **`Connect` address grammar (spec AC-02).** Exactly four decimal octets `0..255` without leading zeros, separated by `.`, then `:` and a decimal port `1..65535` without leading zeros; no whitespace anywhere. Anything else returns `Invalid_Address` with code 0 before any socket is created.
- **`Connect` order (sad.md §6 notes).** Free slot → socket and non-blocking connect → `epoll` registration → move the Listener in. Every step that can fail comes before the move.
- **`Process_Events` and a failing `epoll_wait`.** The trusted contract of `epoll_wait` allows failure (spec AC-14), and `Process_Events` has no error output (spec AC-17, ADR-0006). The only failure that can happen while the Manager is open is `EINTR`: the kernel never restarts `epoll_wait` after a signal handler, and on Linux it also fails after a stop and continue (`SIGTSTP`/`SIGSTOP` then `SIGCONT`, a debugger), even without a handler (`signal(7)`). `EBADF`, `EINVAL` and `EFAULT` would mean a library bug: the `epoll` descriptor is valid while `Is_Open`, the event count is `Capacity`, and the buffer is the library's own. Any failed wait is treated as a wait that returned no kernel events: already pending events are still delivered, then the call returns, possibly before `Timeout`; the caller calls `Process_Events` again, so nothing is lost (owner decision, `api` stage, 2026-12-12; sad.md §6 flow 6).
- **Callbacks only inside `Process_Events` and `Shutdown`**, never inside `Connect`, `Read`, `Write` or a close operation (spec AC-17). Operations called inside a callback only change state and set pending flags (ADR-0004).
- **Proof of a client that ends a Manager's scope.** `Shutdown`'s postcondition `not Holds_Listeners (Self)` proves that no Listener leaks. The last `Shutdown` before the end of the Manager's scope is reported by flow analysis as "set but not used", and spec AC-13 (with N1) allows no flow warnings, so the example client keeps its Manager in a scope that outlives the call, for example as an `in out` parameter of the procedure that runs the event loop.

## 6. `Network.Proof_Instantiation`

```ada
with Network.Generic_Managers;

package Network.Proof_Instantiation with SPARK_Mode is
   pragma Preelaborate;

   type Arbitrary_Context is limited private;
private
   type Arbitrary_Context is null record;
   package Managers is new Network.Generic_Managers (Arbitrary_Context);
end Network.Proof_Instantiation;
```

Proves the generic once for every Context: `Network.Generic_Managers` cannot see into its formal type (spec US-07, N1). The instantiation sits in the private part because a generic cannot be instantiated with a private type before its full declaration. Not intended for Application developers.

## 7. Event contract (per connection)

The Manager calls the callbacks of one Listener in this order, enforced by the per-slot state machine (ADR-0004):

```
Connection  ::= Rejected
              | Connected  Stream_Events  Closed
Stream_Events ::= { Can_Read | Can_Write | Input_Closed | Output_Closed }
```

with these constraints (spec AC-01, AC-03, AC-05, AC-06, AC-07, AC-16, AC-18):

| Rule | Statement |
|---|---|
| Terminal | Exactly one of `Rejected` or `Closed` arrives, never both; nothing follows it; the Listener is freed after it returns. |
| Connected | At most once, before any other Stream event; never after `Rejected`. |
| End events | `Input_Closed` and `Output_Closed` arrive at most once each; `Closed` arrives exactly once, after both. |
| Readiness | No `Can_Read` after `Input_Closed`, no `Can_Write` after `Output_Closed`. `Can_Read` and `Can_Write` come at least once per transition to ready (edge-triggered) and may also come when nothing is ready, with no upper bound on their number; a `Read` or `Write` then returns zero bytes (spec US-02, AC-04, AC-05; ADR-0004). |
| After `Close_Input` | If the callback that called `Close_Input` returns before a `Read` returned zero bytes, `Can_Read` follows even without new data (set by the Manager). Further `Can_Read` come from the readiness the read shutdown reports and from later arrivals of data. Once a `Read` returns zero bytes, `Input_Closed` follows instead. A Listener that neither reads until zero nor calls `Close` may receive no `Input_Closed` and no `Closed` until `Shutdown` (spec AC-08a, AC-18; ADR-0007; sad.md §11). |
| No re-entrancy | No callback starts while another is running, for any connection; events caused by operations inside a callback are delivered after it returns, in the same `Process_Events` call. |
| Context | Every callback receives the Context passed to the `Process_Events` or `Shutdown` call that delivers it; its changes are visible to the caller when the call returns (spec AC-11). |

Error carried by each event:

| Event | `Error` | Cause |
|---|---|---|
| `Rejected` | `Error` (always set) | the kernel's later connect failure: `Refused`, `Unreachable`, `Timed_Out`, or another kind with its code (sad.md flow 4); `Other` with code 0 when `Shutdown` ends a connecting connection (sad.md flow 7) |
| `Input_Closed` | `No_Error` | graceful end of input from the peer; after `Close_Input`, a `Read` that returned zero bytes without a failure; `Close` by the Listener; or `Shutdown` |
| `Input_Closed` | `Is_Error` | a failure, for example `Reset` with the kernel's code (spec AC-07), also after `Close_Input` |
| `Output_Closed` | `No_Error` | `Close_Output`/`Close` by the Listener, or `Shutdown` |
| `Output_Closed` | `Is_Error` | a failure, for example `Reset` with the kernel's code (spec AC-07) |

`Shutdown` delivers only terminal and end events: pending `Can_Read` and `Can_Write` are dropped and unread data is discarded (sad.md §6 notes, flow 7).

## 8. Outcomes per operation

Derived from the `alt` branches of sad.md §6 flows 1, 3, 4, 6 and 8 and from spec §5. The order of the `Connect` rows is the order of its checks.

| Operation | Outcome | `Error` | Listener | Source |
|---|---|---|---|---|
| `Initialize` | success | `No_Error`; `Is_Open` | — | flows 1, 8; ADR-0006 |
| `Initialize` | the kernel refuses the `epoll` set (descriptor limit of the process or the system, or no memory) | `Resources_Exhausted` for those codes (any other code: the kind it maps to), with the kernel's code; not open, no descriptor open, no Listener held | — | flow 8; ADR-0006; sad.md §8 |
| `Connect` | text is not a valid address | `Invalid_Address`, code 0 | kept | flow 3; AC-02 |
| `Connect` | no free slot | `Resources_Exhausted`, code 0 | kept | flow 3; AC-02b |
| `Connect` | no free descriptor | `Resources_Exhausted` with the kernel's code | kept | flow 3; AC-02b |
| `Connect` | the kernel reports the connect failure at once | `Refused`, `Unreachable` or another kind, with the kernel's code | kept | flow 3; AC-02b, AC-03 |
| `Connect` | the `epoll` watch limit is reached | `Resources_Exhausted` with the kernel's code | kept | flow 3; AC-02b |
| `Connect` | connect in progress | `No_Error` | moved in (`null`) | flow 1; AC-01 |
| `Process_Events` | events delivered, or the timeout expired | — | — | flows 1, 4, 6; AC-17 |
| `Process_Events` | a signal interrupts the wait (`EINTR`; any other failure alike) | — (treated as no kernel events, may return before `Timeout`) | — | flow 6; owner decision 2026-12-12 |
| `Shutdown` | always | — ; closed, no Listener held | all freed | flow 7; AC-18 |

## 9. Usage example (informative)

The example client of the testsuite (spec AC-13) follows this shape; the address uses a placeholder port.

```ada
procedure Run
  (Manager : in out Managers.Manager;
   Context : in out Counter_Context)
with Pre => not Managers.Is_Open (Manager)
            and not Managers.Holds_Listeners (Manager)
is
   Listener : Managers.Listener_Access := new Echo_Listener;
   Error    : Network.Errors.Optional_Error;
begin
   Managers.Initialize (Manager, Error);

   if Error.Is_Error then
      Managers.Free (Listener);
      return;
   end if;

   Managers.Connect (Manager, "127.0.0.1:<port>", Listener, Error);

   if Error.Is_Error then
      Managers.Free (Listener);
   else
      for Step in 1 .. 10 loop
         Managers.Process_Events (Manager, Context, Timeout => 0.1);
      end loop;
   end if;

   Managers.Shutdown (Manager, Context);
end Run;
```

A `Can_Read` that reads until zero bytes keeps `not Stream.Is_Input_Closed` as a loop invariant, which `Read`'s `Post'Class` re-establishes on every iteration; the same loop works after `Close_Input` in the same callback, whose `Post'Class` keeps the input open.

## 10. Open questions and deviations

| # | Item | Owner | Due |
|---|---|---|---|
| ~~OQ-1~~ | Resolved 2026-12-12: sad.md §6 flow 6 has the `EINTR` branch, treated as a wait with no kernel events (§5). | `sequences` | done |
| ~~OQ-2~~ | Resolved 2026-12-12: sad.md §6 flow 8 shows the failing `Initialize` (ADR-0006). Applied here: `Initialize` comment (§5), §8 rows. | `sequences` | done |
| ~~OQ-3~~ | Resolved 2026-12-12: spec AC-08a and ADR-0007 keep `Close_Input` without the discard; `Input_Closed` follows the first zero-byte read after it; `Close` and `Shutdown` still discard (sad.md §8 «Close operations», flow 5). Applied here: `Close_Input` `Post'Class`, §4 rules, §7 rules and error table. | `specify`, `design` | done |

Deviations from defaults: none by ADR. The HTTP defaults of the `api` stage (OpenAPI, error envelope, pagination, authentication) do not apply to a `library-sdk` surface; the Error kind value plus code replaces the error envelope.
