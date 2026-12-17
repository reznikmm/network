Network
=======

[![CI](https://github.com/reznikmm/network/actions/workflows/ci.yml/badge.svg)](https://github.com/reznikmm/network/actions/workflows/ci.yml)
[![REUSE status](https://api.reuse.software/badge/github.com/reznikmm/network)](https://api.reuse.software/info/github.com/reznikmm/network)

An asynchronous TCP library for Ada 2022, written in SPARK and packaged
as an Alire crate.

One Manager can listen on numeric IPv4 endpoints and open outgoing connections.
Each established connection exposes the same bidirectional Stream. Setup errors
return immediately. Later events reach the application's callbacks. Network
errors carry an operating-system code and one of `Invalid_Address`,
`Address_In_Use`, `Refused`, `Unreachable`, `Timed_Out`, `Reset`,
`Resources_Exhausted` or `Other`. Exhaustive case statements must cover
the new `Address_In_Use` literal.

The library targets SPARK Silver. GNATprove 16.2 cannot yet analyze the
derived listener and TCP interfaces. See the
[verification report](docs/features/split-stream-listener/verification.md).

## Status

Version `0.1.0-dev`, not published to the Alire index; the API may change.

Limits of v1:

- Linux and epoll only;
- one slot per listening socket or data connection until release;
- numeric IPv4 addresses only (`"a.b.c.d:port"`; no IPv6, no host names);
- no connect timeout: a connect ends when the operating system gives up.

## Public Units

- `Network.Errors` - `Error_Kind`, `Error`, `Optional_Error`, `Description`
- `Network.Streams` - the `Stream` interface: `Read`, `Write`, `Close_Input`,
  `Close_Output`, `Close`; every operation returns at once
- `Network.Generic_Listeners` defines the five stream callbacks
- `Network.Generic_Managers` defines connection and server listeners and
  provides `Initialize`, `Connect`, `Listen`, `Process_Events` and `Shutdown`

See the [public API](docs/features/split-stream-listener/contracts/public-api.md)
and [event order](docs/features/split-stream-listener/contracts/events.md).

## Using The Library

Instantiate `Generic_Listeners` once per application context. Pass that same
instance to each manager that shares the callbacks. A protocol can extend
`Listeners.Stream_Listener` with only five operations. The server returns a fresh
connection listener from `Accepted`. On immediate `Connect` failure the caller
keeps the listener and can free it. Success transfers ownership to the manager.
`Rejected` ends a failed attempt without creating a stream. On either successful
path, `Connected` returns a fresh stream listener.

Save the error passed to `Input_Failed` or `Output_Failed` in per-connection
state before the matching closure receives True. A clean end receives False.
Never retain the borrowed stream. Callbacks run serially. To stop, set a flag
and call `Shutdown` after `Process_Events` returns. After both ends close, the
manager calls `Closed`, then `Disconnected`, then frees the stream listener
and the connection listener in that order.

This minimal client closes immediately on connection. The factory shows how
a server can return a fresh instance of the same type for each peer.

```ada
with Network.Errors;
with Network.Generic_Listeners;
with Network.Generic_Managers;
with Network.Streams;

procedure Migration is
   type State is record
      Done : Boolean := False;
      Input, Output, Rejection : Network.Errors.Optional_Error;
   end record;

   package Listeners is new Network.Generic_Listeners (State);

   package Managers is new Network.Generic_Managers (Listeners);

   type Handler is new Managers.Connection_Listener with null record;

   type Stream_Handler is new Listeners.Stream_Listener with null record;

   overriding
   procedure Input_Failed
     (Self : in out Handler;
      Error : Network.Errors.Error;
      Context : in out State);

   overriding
   procedure Output_Failed
     (Self : in out Handler;
      Error : Network.Errors.Error;
      Context : in out State);

   overriding
   procedure Disconnected
     (Self : in out Handler;
      Context : in out State) is null;

   overriding procedure Connected
     (Self : in out Handler; Stream : in out Network.Streams.Stream'Class;
      Context : in out State;
      Listener : out Managers.Stream_Listener_Access);

   overriding procedure Rejected
     (Self : in out Handler; Error : Network.Errors.Error;
      Context : in out State);

   overriding procedure Can_Read
     (Self : in out Stream_Handler; Stream : in out Network.Streams.Stream'Class;
      Context : in out State) is null;

   overriding procedure Can_Write
     (Self : in out Stream_Handler; Stream : in out Network.Streams.Stream'Class;
      Context : in out State) is null;

   overriding procedure Input_Closed
     (Self : in out Stream_Handler; Stream : in out Network.Streams.Stream'Class;
      Error : Boolean; Context : in out State);

   overriding procedure Output_Closed
     (Self : in out Stream_Handler; Stream : in out Network.Streams.Stream'Class;
      Error : Boolean; Context : in out State);

   overriding procedure Closed
     (Self : in out Stream_Handler; Context : in out State);

   procedure Connected
     (Self : in out Handler; Stream : in out Network.Streams.Stream'Class;
      Context : in out State;
      Listener : out Managers.Stream_Listener_Access) is
   begin
      Listener := new Stream_Handler;
      Stream.Close;
   end Connected;

   overriding
   procedure Input_Failed
     (Self : in out Handler;
      Error : Network.Errors.Error;
      Context : in out State) is
   begin
      Context.Input := (True, Error);
   end Input_Failed;

   overriding
   procedure Output_Failed
     (Self : in out Handler;
      Error : Network.Errors.Error;
      Context : in out State) is
   begin
      Context.Output := (True, Error);
   end Output_Failed;

   procedure Rejected
     (Self : in out Handler; Error : Network.Errors.Error;
      Context : in out State) is
   begin
      Context.Rejection := (True, Error);
      Context.Done := True;
   end Rejected;

   procedure Input_Closed
     (Self : in out Stream_Handler; Stream : in out Network.Streams.Stream'Class;
      Error : Boolean; Context : in out State) is
   begin
      pragma Assert (Context.Input.Is_Error = Error);
   end Input_Closed;

   procedure Output_Closed
     (Self : in out Stream_Handler; Stream : in out Network.Streams.Stream'Class;
      Error : Boolean; Context : in out State) is
   begin
      pragma Assert (Context.Output.Is_Error = Error);
   end Output_Closed;

   procedure Closed (Self : in out Stream_Handler; Context : in out State) is
   begin
      Context.Done := True;
   end Closed;

   type Server is new Managers.Server_Listener with null record;

   overriding procedure Accept_Failed
     (Self : in out Server; Error : Network.Errors.Error;
      Context : in out State) is null;

   overriding procedure Accepted
     (Self : in out Server; Remote_Address : Managers.IPv4_Octets;
      Remote_Port : Managers.Port_Number; Context : in out State;
      Listener : out Managers.Connection_Listener_Access) is
   begin
      Listener := new Handler;
   end Accepted;

   Manager : Managers.Manager (Capacity => 16);
   Context : State;
   Listener : Managers.Connection_Listener_Access;
   Error : Network.Errors.Optional_Error;
begin
   Managers.Initialize (Manager, Error);
   if Error.Is_Error then
      return;
   end if;

   Listener := new Handler;
   Managers.Connect (Manager, "127.0.0.1:7000", Listener, Error);
   if Error.Is_Error then
      Managers.Free (Listener);
   else
      while not Context.Done loop
         Managers.Process_Events (Manager, Context, Timeout => 0.1);
      end loop;
   end if;
   Managers.Shutdown (Manager, Context);
end Migration;
```

Data readiness is edge-triggered: in `Can_Read` read until `Read` returns zero
bytes. A `Write` that accepts fewer bytes than given means there is no room for
now; `Can_Write` follows when there is room again.

## Examples

- [`examples/tcp_echo_server`](examples/tcp_echo_server) listens on
  `127.0.0.1:8080`. A successful `Listen` transfers the server to the
  Manager until `Shutdown`. Each ready listening socket gets one accept
  attempt per wait. `Accepted` receives the peer endpoint and returns
  a fresh listener. `Accept_Failed` reports admission errors, including local
  capacity exhaustion. See the [server contract](docs/features/network-server/contracts/public-api.md).

- [`examples/tcp_client`](examples/tcp_client) - a simple TCP client: sends one
  line, ends its output and prints the reply until the peer closes. The Listener
  package (`Simple_Clients`) is in SPARK and the main program is plain
  Ada.

  ```sh
  cd examples/tcp_client
  alr build
  ./bin/tcp_client 127.0.0.1:7000 "Hello"
  ```

  To try it, start a peer first, for example `nc -l 127.0.0.1 7000`: type a
  reply and press Ctrl-D to end it. Without an end of the reply the client gives
  up after about 10 seconds.

- `testsuite/src/example_clients.adb` - a SPARK echo client which
  the testsuite runs against a loopback peer.

## Repository Layout

- `source/` - library units (`Network.*` packages)
- `network.gpr` - root GPR project file; package `Prove` holds the proof switches
- `alire.toml` - root crate metadata and test action
- `testsuite/` - separate Alire crate with the tests
  ([trendy_test](https://github.com/pyjarrett/trendy_test))
- `examples/` - example crates that use the library
- `scripts/check-proof-annotations.sh` - fails when code leaves the proof
  (no `SPARK_Mode`, `pragma Assume`, GNATprove annotations, and so on)
- `docs/` - specification, architecture (SAD), ADRs and API contract
- `.github/workflows/ci.yml` - build, proof, annotation scan and tests
- `AGENTS.md` - repository-specific instructions for coding agents

## Requirements

- [Alire](https://alire.ada.dev/) 2.1 or newer
- GNAT toolchain compatible with Ada 2022 (CI uses `gnat_native` 16.1.0)
- `gnatprove` 16.2.0, only to run the proof

## Build, Prove And Test

From repository root:

```sh
alr build
alr exec -- gnatprove -P network.gpr
scripts/check-proof-annotations.sh
alr test
```

Run the testsuite crate directly:

```sh
alr -C testsuite run
testsuite/compile/check.sh
```

Prove the example client of the testsuite:

```sh
cd testsuite
alr build
alr exec -- gnatprove -P testsuite.gpr -u example_clients.adb stream_usage_proof.adb \
  --level=0 --checks-as-errors=on --warnings=error
```

Prove the Listener package of the TCP client example:

```sh
cd examples/tcp_client
alr build
alr exec -- gnatprove -P tcp_client.gpr -u simple_clients.adb
```

`gnatprove` is not part of the default GNAT toolchain; install it with
`alr install gnatprove` and put it on `PATH`.

## Maintainer

[Max Reznik](https://github.com/reznikmm)

## License

Licensed under Apache-2.0 WITH LLVM-exception. See `LICENSES/` and `REUSE.toml`.
