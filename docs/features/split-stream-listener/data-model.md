---
status: Draft
owner: "Backend Lead"
reviewers: []
updated_at: "2026-12-16"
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
    Connection {
        Connection_Data Data
    }
    Connection_Data {
        Connection_State State
        Pending_Events Pending
        Error Rejection
        Optional_Error Input_End
        Optional_Error Output_End
        Optional_Error Current_Error
    }
    Manager ||--|{ Slot : "contains"
    Slot ||--o| Server_Listener : "owns when Listening"
    Slot ||--o| Connection_Listener : "owns when Connecting or Connected"
    Slot ||--o| Connection : "holds when Connecting or Connected"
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

### Listener roles and transfers

The application instantiates Network.Generic_Listeners with a limited private Context of unknown discriminants. Network.Generic_Managers takes that instance as Listeners. All callbacks share Listeners.Context through an in out parameter. The Manager borrows it during dispatch.

| Role | Data passed to the callback in addition to Self and Context |
|---|---|
| Stream_Listener.Can_Read, Can_Write | Network.Streams.Stream'Class, with the corresponding direction open |
| Stream_Listener.Input_Closed, Output_Closed | Same stream view with the corresponding direction closed, plus Boolean Error |
| Stream_Listener.Closed | None |
| Connection_Listener.Connected | General stream view with both directions open |
| Connection_Listener.Rejected | Network.Errors.Error only |
| Server_Listener.Create_Listener | IPv4_Octets (four values in 0 .. 255), Port_Number (1 .. 65_535), and an out Connection_Listener_Access |

Stream_Listener is a limited interface independent of Network.Errors. Connection_Listener extends it with both abstract setup callbacks. Concrete clients and factory products must implement both. Replace Listener and Listener_Access directly in examples and tests without an adapter (AC-01, AC-09, AC-10).

* **Outgoing (AC-05, AC-06, AC-06a).** Connect takes a non-null in out Connection_Listener_Access, a String address and an unconstrained out Optional_Error. Immediate failure leaves the caller's listener untouched and delivers nothing. Success returns No_Error and nulls the caller's access. The first callback is Connected or terminal Rejected. Pending shutdown delivers Rejected once with Other and code 0. The Manager releases the listener after rejection returns and before Shutdown returns.
* **Incoming (AC-07).** Each successful acceptance transfers a fresh non-null listener from Create_Listener into its own connection slot. Connected runs first. The listening slot retains the factory.

### Connection and Connection_Data

Connection implements Network.TCP.Stream, which extends Network.Streams.Stream. Its Data record owns the following state relevant to dispatch.

| Field | Ada type | Lifetime and constraints |
|---|---|---|
| State, Socket | Connection_State, Network.Linux.Descriptor | Closed initially. Socket is No_Descriptor exactly in Closed or Released. Connecting and Connected hold a descriptor. |
| Pending | Pending_Events | Initially all False. Take_Event selects one event per delivery. |
| Input_End_Due, Output_End_Due | Boolean | Initially False. Track directional ends due or already delivered. |
| Input_Is_Closed, Output_Is_Closed | Boolean | Initially False. Track closure visible to the listener. |
| Rejection | Network.Errors.Error | Initially Other with code 0. Setup failure supplies the original cause directly to Rejected. |
| Input_End, Output_End | Network.Errors.Optional_Error | Independent causes, initially No_Error. A clean end also has No_Error. |
| Current_Error | Network.Errors.Optional_Error | New per-connection snapshot, initially No_Error. Only Deliver publishes and clears it through private connection operations. |

### Error values and visibility

| Field | Ada type | Constraint |
|---|---|---|
| Optional_Error.Is_Error | Boolean | Defaults to False. No_Error has no Value component. |
| Optional_Error.Value | Error | Present exactly when Is_Error is True |
| Error.Kind | Error_Kind | Invalid_Address, Address_In_Use, Refused, Unreachable, Timed_Out, Reset, Resources_Exhausted or Other |
| Error.Code | Operating_System_Code | 0 .. 2**31 - 1. Preserve the original operating-system code. Library-detected failures use 0. |

For each directional closure, Take_Event copies the selected cause before any final descriptor release. Deliver publishes that value even in Released and passes its Is_Error discriminant as Error. The snapshot survives stream operations during the callback. On normal return Deliver clears it to No_Error. Publishing and clearing preserve the descriptor, State, Pending and both end causes (AC-02, AC-03, AC-04).

Network.TCP.Last_Error (Stream) on the general view and Stream.Last_Error on the TCP class-wide view return Optional_Error by value without an event precondition. Only the queried stream's active failed closure exposes a cause. Repeated reads agree, and a saved copy survives both closures. A shared failure appears independently in both callbacks. Clean closures, unrelated transports, healthy streams and valid queries outside that interval return No_Error.

Dispatch is serialized. Either direction can end first. Deliver its closure once without waiting for the other direction, suppress further readiness for that direction and keep the other usable. After both closures, dispatch Closed once and release the listener after it returns (AC-08, AC-08a).

## Indexes

| Access path | Query it serves |
|---|---|
| Manager.Slots (Index) | Resolve the registration for a poll event using its existing slot number. |
| Connection.Data.Current_Error | Read the current diagnostic directly without searching slots or consulting the kernel. |

Neither operation needs a database index. The model adds no persistent keys, audit columns, migrations or seed data.

## Test fixtures

Use the Ada testsuite to exercise both half-close orders, a shared failure, a healthy second stream, a saved copy after release, pending shutdown and fresh factory products. Compile negative clients for each missing abstract primitive and for stream-only listeners supplied to either ownership boundary.
