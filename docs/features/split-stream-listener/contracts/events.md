---
status: Draft
owner: "Backend Lead"
reviewers: []
updated_at: "2026-12-17"
feature_size: "M"
---

# Listener events — split-stream-listener

The Manager dispatches these [Ada callbacks](public-api.md) serially in the application process. Each row gives the arguments after the receiving Self and omits the shared in out Context. Stream denotes the borrowed in out Network.Streams.Stream'Class view. All arguments are required. Event names are Ada primitive names.

## Admission and setup

| Consumer | Event and payload | Example and outcome |
|---|---|---|
| Server_Listener | Accepted (IPv4_Octets, Port_Number, out Connection_Listener_Access) | After registration, peer [192, 0, 2, 2] on port 50000 gets a fresh non-null connection owner. |
| Server_Listener | Accept_Failed (Network.Errors.Error) | Forward the acceptance or registration error, or (Resources_Exhausted, 0) for full capacity. Skip Accepted and all connection events. Keep listening. |
| Connection_Listener | Connected (Stream, out Stream_Listener_Access) | On either path, the first callback runs once with both directions open. Transfer a separate fresh non-null stream owner before any stream event. |
| Connection_Listener | Rejected (Network.Errors.Error) | A failed outgoing attempt after transfer delivers only the original error, for example (Refused, 111). Release the connection owner on return. |

Immediate Connect failure schedules nothing. Accepted runs once per successful admission. An accepted connection never receives Rejected. Neither rejection nor admission failure creates a stream listener.

## Established connection

| Consumer | Event and payload | Example and delivery rule |
|---|---|---|
| Stream_Listener | Can_Read (Stream) | Input ready, even after output ends. Stop at Input_Closed. |
| Stream_Listener | Can_Write (Stream) | Output ready, even after input ends. Stop at Output_Closed. |
| Connection_Listener | Input_Failed (Network.Errors.Error) | Deliver (Reset, 104) once before failed Input_Closed. Skip on clean input. |
| Connection_Listener | Output_Failed (Network.Errors.Error) | Deliver (Other, 32) once before failed Output_Closed. Skip on clean output. |
| Stream_Listener | Input_Closed (Stream, Boolean) | False on clean input end, True after Input_Failed returns. |
| Stream_Listener | Output_Closed (Stream, Boolean) | False on clean output end, True after Output_Failed returns. |
| Stream_Listener | Closed | Last stream event, once after both closures. |
| Connection_Listener | Disconnected | Last connection event, once after Closed returns. |

Deliver each closure once when due. Either direction may finish first. The other remains usable. For example, clean input may be followed by Can_Write, Output_Failed, Output_Closed (True), Closed and Disconnected. Keep both listeners until Disconnected returns. Release the stream listener first and the connection listener second, each once, before reusing the slot.

Preserve the cause through descriptor release. A shared failure delivers the same kind and code once per direction, with both flags True. Separate failures retain their own causes. Only the affected connection listener receives diagnostics. A healthy connection closing cleanly gets two False flags.

## Shutdown and delivery guarantees

A callback may set a stop flag in Context. The Manager ignores that flag and finishes ordinary dispatch. After Process_Events returns with the Manager open, the application may call Shutdown. Never call Shutdown from a callback on the same Manager, including during shutdown.

Reject each pending attempt once with (Other, 0). Close remaining open directions cleanly without new diagnostics. Preserve recorded failures and deliver only outstanding events in the order above. Shutdown returns synchronously with all listeners released and the Manager closed.

[Runtime flows](../sad.md#6-runtime-view) use direct calls. There is no message identifier, replay, retry queue or dead-letter queue. Repeated readiness reflects new dispatch decisions.
