# Split stream and connection listeners

## Unreleased · Breaking Ada API change

A protocol can now implement just five stream callbacks. TCP diagnostics go to the connection owner, so the protocol can handle readiness and closure without depending on transport error types. See the [feature goals](spec.md) and [listener ownership decision](adr/0008-separate-listener-interfaces-and-own-two-objects-per-connection.md).

## Migrating a client or server

1. Move the protocol into a `Stream_Listener` implementing `Can_Read`, `Can_Write`, `Input_Closed`, `Output_Closed` and `Closed`. The two directional closure callbacks receive a Boolean error flag.
2. Pass a fresh `Connection_Listener` to `Connect` or return one from `Server_Listener.Accepted`. A startup error leaves the caller's reference intact. Successful submission transfers ownership to the manager. A rejected attempt receives only `Rejected`.
3. Return a fresh stream listener from `Connected`. Copy any diagnostic you need in `Input_Failed` or `Output_Failed` before the corresponding closure. See [directional failures](adr/0007-deliver-directional-failures-to-connection-listeners.md).
4. Keep both listeners under manager ownership. After `Closed` and `Disconnected`, the manager frees the stream listener first. Request a stop through context and call [synchronous shutdown](adr/0006-keep-shutdown-synchronous-outside-callbacks.md) after dispatch returns.

See the [migration example](../../../README.md) and [public API](contracts/public-api.md). Rebuild the library and consumers together. No configuration change is required. To roll back, restore the previous library and matching consumer implementations together.

## Verification status

The [review](_review/review-2026-12-17.md) remains open on two test coverage gaps involving the original shared error code (AC-03) and per-direction checks across concurrent peers (AC-04).
