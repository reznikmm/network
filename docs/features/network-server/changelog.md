# Changelog — network-server

## Linux TCP servers can share the client event loop

Applications can now listen on multiple numeric IPv4 endpoints and handle
incoming and outgoing connections with one bounded Manager. Accepted peers
use the existing connection callbacks, including independent input and
output closure. See the [server specification](spec.md) and
[public API](contracts/public-api.md).

## How to use

1. Allocate one Manager slot per listening endpoint plus one per simultaneous
   connection. Implement `Server_Listener.Create_Listener` and `Accept_Failed`.
2. Call `Listen` with an endpoint such as `127.0.0.1:8080`. Success clears
   the caller's server reference. On failure, retry or free the retained
   server. Port zero returns `Invalid_Address` with code zero.
3. Drive `Process_Events`. The factory receives the peer address and port.
   Return a fresh listener for each peer. Its first event is `Connected`.
   Call `Shutdown` to release the Manager's sockets and listeners.

Run `alr -C examples/tcp_echo_server run` to try the
[echo server](../../../examples/tcp_echo_server/src/tcp_echo_server.adb).
It listens on loopback port 8080 and has room for 32 connected peers.

## Operational notes

The Manager [processes existing connections first](adr/0005-process-existing-connections-before-accepting-new-ones.md)
so a slot released during dispatch can serve a waiting peer.
[Level-triggered readiness](adr/0002-use-level-triggered-listening-sockets.md)
keeps queued peers visible on later waits. At capacity, the Manager closes
the excess peer before calling `Accept_Failed`. Listening continues.

The Manager [registers the socket before invoking the factory](adr/0003-adopt-accepted-sockets-before-calling-the-factory.md).
Provision storage for peak capacity. An exception escaping the factory
can leak the descriptor.

Update exhaustive error handling for [`Address_In_Use`](adr/0006-map-address-in-use-in-the-shared-error-converter.md)
in the shared error mapping. No data migration or feature flag is required.
To roll back, redeploy the previous application and library together.

## Acceptance criteria delivered

AC-01–AC-07 and AC-13 cover registration, ownership and admission.
AC-08–AC-12 and AC-14–AC-15 cover connection events, recovery, shared
loopback and shutdown. AC-16–AC-17 cover client compatibility and Silver
proof. See the [verification record](verification.md) and [final review](_review/review-2026-12-16-r3.md).
