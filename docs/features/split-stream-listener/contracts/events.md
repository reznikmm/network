---
status: Draft
owner: "Backend Lead"
reviewers: []
updated_at: "2026-12-16"
feature_size: "M"
---

# Listener events — split-stream-listener

The Manager dispatches these [Ada callbacks](public-api.md) serially in the application process. Each row gives the arguments after the receiving Self and omits the shared in out Context. Stream denotes the borrowed in out Network.Streams.Stream'Class view. All arguments are required. Event names are Ada primitive names.

## Setup

| Consumer | Event and payload | Trigger and outcome |
|---|---|---|
| Server_Listener | Create_Listener (IPv4_Octets, Port_Number, out Connection_Listener_Access) | Each accepted peer gets a fresh non-null owner. The Manager stores it separately from the factory. |
| Connection_Listener | Connected (Stream) | First event after acceptance or outgoing establishment. Both directions are open. |
| Connection_Listener | Rejected (Network.Errors.Error) | First and only event on failed outgoing setup after transfer. No Stream. Release after return. |

For example, a refused pending connection delivers Rejected with the original Refused kind and code. Shutdown during pending setup delivers Rejected once with (Other, 0) and releases the owner before Shutdown returns. Immediate Connect failure produces no event. An incoming listener must implement Rejected even though acceptance starts with Connected.

## Established stream

The Connection_Listener receives these inherited Stream_Listener events.

| Event and payload | Example delivery | Failure or excluded delivery |
|---|---|---|
| Can_Read (Stream) | Input ready, including after output ends | Never after Input_Closed |
| Can_Write (Stream) | Output ready, including after input ends | Never after Output_Closed |
| Input_Closed (Stream, Boolean) | False on clean input end | True on input failure |
| Output_Closed (Stream, Boolean) | False on clean output end | True on output failure |
| Closed | Once after both closures, then release on return | No early delivery, Stream or error argument, even after two failures |

Readiness can recur. Deliver each closure once as soon as due. Keep the opposite open direction usable. For example, clean input may be followed by Can_Write, failed output and Closed. The reverse order follows the same rules.

## Diagnostic lifetime and delivery guarantees

1. Copy the selected direction's cause before final descriptor release. Keep the other cause independent.
2. Publish that copy on this connection for the entire directional callback. Error equals the copy's Is_Error. Repeated Last_Error calls agree even across stream operations.
3. Clear the snapshot to No_Error on normal return. A copy saved in Context survives listener release.

A shared failure supplies the same kind and code twice, once per direction, with a clear between callbacks. Clean ends, a healthy second stream and valid queries before or after delivery expose No_Error.

[Runtime flows](../sad.md#6-runtime-view) use direct calls. There is no message identifier, replay, retry queue or dead-letter queue. Repeated readiness reflects new dispatch decisions.
