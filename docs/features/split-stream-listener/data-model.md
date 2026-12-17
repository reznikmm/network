---
status: Draft
owner: "Backend Lead"
reviewers: []
updated_at: "2026-12-17"
feature_size: "M"
---

# Data model — split-stream-listener

## ER diagram

The Manager owns registrations in memory. The diagram shows the target ownership of slots and their payloads, including the data embedded in each Connection. The application owns Context and any diagnostic copies it saves there. See [architecture §§4–8](sad.md) and [acceptance criteria](spec.md#5-acceptance-criteria).

```mermaid
erDiagram
    Manager {
        Positive Capacity
        Slot_Array Slots
    }
    Slot {
        Slot_Kind Kind
        Server_Listener_Access Server
        Connection_Listener_Access Listener
    }
    Server_Listener
    Connection_Listener
    Stream_Listener
    Connection {
        Connection_Data Data
    }
    Connection_Data {
        Connection_State State
        Pending_Events Pending
        Error Rejection
        Optional_Error Input_End
        Optional_Error Output_End
    }
    Manager ||--|{ Slot : "contains"
    Slot ||--o| Server_Listener : "owns when Listening"
    Slot ||--o| Connection_Listener : "owns when Connecting or Connected"
    Slot ||--o| Connection : "holds when Connecting or Connected"
    Slot ||--o| Stream_Listener : "owns after Connected returns"
    Connection ||--|| Connection_Data : "embeds"
```

## Entities

### Manager and Slot

| Field | Ada type | Constraint |
|---|---|---|
| Manager.Capacity | Positive | Fixed for the Manager lifetime |
| Manager.Slots | Slot_Array (1 .. Capacity) | Initially all Available. A slot index can be reused after release. |
| Slot.Kind | Slot_Kind | Available has no payload. Listening and the two connection variants are mutually exclusive. |
| Slot.Server, Slot.Socket | Server_Listener_Access, Network.Listening_Sockets.Socket | Listening requires a non-null factory and an open socket. |
| Slot.Listener, Slot.Connection | Connection_Listener_Access, Network.Connections.Connection | Connecting and Connected require a non-null owner of a Connection_Listener'Class object alongside its connection. |
| Stream listener owner | Access to Listeners.Stream_Listener'Class | Absent during setup. Connected returns a fresh non-null owner distinct from the connection listener. Both reside in the same slot. |

### Listener roles and transfers

The application supplies a limited Context of unknown discriminants through Network.Generic_Listeners. Network.Generic_Managers takes that instance as Listeners. Each callback borrows the application's Context in out. The three limited interfaces are independent (AC-01, AC-09).

| Interface | Callback data beyond Self and Context |
|---|---|
| Server_Listener | Accepted receives peer IPv4_Octets and Port_Number and returns a fresh Connection_Listener_Access. Accept_Failed receives the admission error. |
| Connection_Listener | Connected receives a general stream with both directions open and returns a fresh stream listener. Rejected, Input_Failed and Output_Failed each receive a Network.Errors.Error. Disconnected takes no additional data. |
| Stream_Listener | Can_Read and Can_Write receive Network.Streams.Stream'Class with the relevant direction open. Input_Closed and Output_Closed receive the stream with that direction closed and a Boolean Error flag. Closed takes no additional data. |

**Outgoing (AC-05–06a).** Immediate Connect failure leaves the caller's reference unchanged and produces no callback. Successful registration clears that reference. The Manager calls Connected once on establishment. If setup fails, it calls only Rejected with the original cause and releases the connection listener on return. Shutdown of a pending attempt follows the same rejection path with Other and code 0. Neither rejection creates a stream listener.

**Incoming (AC-07–07a).** The listening slot retains its server listener. After Accepted, the new connection receives Connected first and never receives Rejected. A socket or capacity failure produces only Accept_Failed on the server listener. The server continues listening.

### Connection and Connection_Data

Connection implements Network.Streams.Stream directly. Its Data record owns the following state relevant to dispatch.

| Field | Ada type | Lifetime and constraints |
|---|---|---|
| State, Socket | Connection_State, Network.Linux.Descriptor | Closed initially. Socket is No_Descriptor exactly in Closed or Released. Connecting and Connected hold a descriptor. |
| Pending | Pending_Events | Initially all False. Take_Event selects one event per delivery. |
| Input_End_Due, Output_End_Due | Boolean | Initially False. Track directional ends due or already delivered. |
| Input_Is_Closed, Output_Is_Closed | Boolean | Initially False. Track closure visible to the listener. |
| Rejection | Network.Errors.Error | Initially Other with code 0. Setup failure supplies the original cause directly to Rejected. |
| Input_End, Output_End | Network.Errors.Optional_Error | Independent causes, initially No_Error. A clean end also has No_Error. |

### Error values and visibility

| Field | Ada type | Constraint |
|---|---|---|
| Optional_Error.Is_Error | Boolean | Defaults to False. No_Error has no Value component. |
| Optional_Error.Value | Error | Present exactly when Is_Error is True |
| Error.Kind | Error_Kind | Invalid_Address, Address_In_Use, Refused, Unreachable, Timed_Out, Reset, Resources_Exhausted or Other |
| Error.Code | Operating_System_Code | 0 .. 2**31 - 1. Preserve the original operating-system code. Library-detected failures use 0. |

For each pending directional closure, Take_Event copies the selected Optional_Error into a local value that survives descriptor release. Dispatch checks Is_Error before reading Value. For a failure, the affected connection listener receives Input_Failed or Output_Failed exactly once with the original kind and code. After that callback returns, the stream listener receives the matching closure with Error true. Clean closure delivers only the closure with Error false (AC-02–04).

A shared failure supplies the same cause once per direction. Separate causes remain independent. The application can save a copy in Context beyond disconnection. No diagnostic getter or per-callback error field is needed (AC-10).

### Completion and reuse

Dispatch runs one callback at a time per Manager. Either direction may close first. Its readiness events cease immediately while the other direction remains usable. After both closures, deliver Closed once, wait for its return, then deliver Disconnected once. Retain both listeners until Disconnected returns. Release the stream listener first, then the connection listener, and clear the slot before reuse (AC-08–08a).

Call Shutdown outside callbacks on the dispatching Manager. It closes any remaining open directions cleanly, preserves recorded failures and delivers only outstanding events. It returns with the Manager closed and all listeners released (AC-08b).

## Indexes

| Access path | Query it serves |
|---|---|
| Manager.Slots (Index) | Resolve the registration for a poll event using its existing slot number. |
| Connection.Data.Input_End or Output_End | Read the pending direction's cause once without querying the released socket. |

Neither operation needs a database index. The model adds no persistent keys, audit columns, migrations or seed data.

## Test fixtures

Use Ada test listeners with a shared Context to record callback order, identities, saved causes and release order. Cover both half-close orders, shared and distinct failures, a healthy second connection, slot reuse, admission failure and shutdown during setup and after establishment. Compile negative clients for missing primitives and incorrect listener types at Connect, Accepted and Connected.
