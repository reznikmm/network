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

The whole library, its epoll core included, is proved at the SPARK Silver level
with no unproved and no justified checks. Only the operating-system binding
(the body of `Network.Linux`) is outside the analysis; its specification is the
list of trusted contracts. Client code written against the library can be proved
too.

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
- `Network.Generic_Managers` - generic over the application `Context`: the
  `Listener` and `Server_Listener` interfaces, `Initialize`, `Connect`, `Listen`,
  `Process_Events` and `Shutdown`

The full contract, including the order of events, is in
[docs/features/network-spark/contracts/public-api.md](docs/features/network-spark/contracts/public-api.md).

## Using The Library

Instantiate `Network.Generic_Managers` with your Context type, derive a Listener
from `Listener` and override its seven callbacks (`Connected`, `Rejected`,
`Can_Read`, `Can_Write`, `Input_Closed`, `Output_Closed`, `Closed`). Callbacks
have `Global => null`: the Context passed to `Process_Events` is their only path
to the application state.

```ada
package Managers is new Network.Generic_Managers (My_Context);

Manager  : Managers.Manager (Capacity => 16);
Context  : My_Context;
Listener : Managers.Listener_Access := new My_Listener;
Error    : Network.Errors.Optional_Error;

Managers.Initialize (Manager, Error);
Managers.Connect (Manager, "127.0.0.1:7000", Listener, Error);
--  Without error the Manager owns the Listener (Listener = null);
--  with an error the caller keeps it and frees it with Managers.Free

while not Context.Done loop
   Managers.Process_Events (Manager, Context, Timeout => 0.1);
end loop;

Managers.Shutdown (Manager, Context);
```

Data readiness is edge-triggered: in `Can_Read` read until `Read` returns zero
bytes. A `Write` that accepts fewer bytes than given means there is no room for
now; `Can_Write` follows when there is room again.

## Examples

- [`examples/tcp_echo_server`](examples/tcp_echo_server) listens on
  `127.0.0.1:8080`. A successful `Listen` transfers the server to the
  Manager until `Shutdown`. Each ready listening socket gets one accept
  attempt per wait. `Create_Listener` receives the peer endpoint and returns
  a fresh listener. `Accept_Failed` reports admission errors, including local
  capacity exhaustion. See the [server contract](docs/features/network-server/contracts/public-api.md).

- [`examples/tcp_client`](examples/tcp_client) - a simple TCP client: sends one
  line, ends its output and prints the reply until the peer closes. The Listener
  package (`Simple_Clients`) is in SPARK and proved; the main program is plain
  Ada.

  ```sh
  cd examples/tcp_client
  alr build
  ./bin/tcp_client 127.0.0.1:7000 "Hello"
  ```

  To try it, start a peer first, for example `nc -l 127.0.0.1 7000`: type a
  reply and press Ctrl-D to end it. Without an end of the reply the client gives
  up after about 10 seconds.

- `testsuite/src/example_clients.adb` - an echo client proved at Silver, which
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
