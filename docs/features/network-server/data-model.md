---
status: Draft
owner: "Backend Lead"
reviewers: []
updated_at: "2026-12-16"
feature_size: "M"
---

# Data model — network-server

The Manager owns all socket registrations and callback objects in this model. State lasts for the lifetime of the registration. The library never logs or persists peer addresses or payloads. No database schema changes are required ([SAD §§4–8](sad.md)).

## ER diagram

Each relationship below describes ownership within one Manager. The two optional pairs of resources are mutually exclusive. The slot kind determines which pair is present.

```mermaid
erDiagram
    Manager ||--|| Poll_Set : owns
    Manager ||--|{ Slot : contains
    Slot ||--o| Listening_Socket : owns
    Slot ||--o| Server_Listener : owns
    Slot ||--o| Connection : holds
    Slot ||--o| Listener : owns
    Manager {
        Positive Capacity
    }
    Slot {
        Slot_Kind Kind
    }
```

## Entities

### Manager and registrations

The existing [Manager](../../../source/network-generic_managers.ads) is the aggregate root. A slot index identifies one registration within its Manager until cleanup. Reusing the index creates a new registration.

| Field | Type | Constraint |
|---|---|---|
| Capacity | Positive | Fixed for all listening, outgoing and accepted sockets combined |
| Poll | Network.Polls.Poll_Set | One shared poll set |
| Slots | Slot_Array (1 .. Capacity) | Initialize every element to Available |
| Events | Network.Polls.Poll_Event_Array (1 .. Capacity) | Only entries returned by the current wait describe readiness |

Each [Poll_Event](../../../source/network-polls.ads) carries a Slot number and Boolean Input, Output, Error and Hang_Up flags. Apply existing connection events, drain callbacks and reclaim completed slots before admission. Inspect only stable listening registrations during admission, then dispatch new connection events. This prevents a previous occupant's readiness from reaching a new Listener (ADR-0005).

### Slot and owned objects

The proposed Kind discriminant selects the following variants (ADR-0001). Connecting and Connected share their fields. Only Available permits allocation.

| Kind | Owned values | Lifetime |
|---|---|---|
| Available | None | A successful operation installs a complete variant. |
| Listening | One listening socket and one non-null Server_Listener | Successful Listen clears the caller's owning reference. Accept failures leave both resources in place. |
| Connecting | One outgoing Connection and one non-null Listener | Establishment preserves the pair and changes Kind before the Connected callback. Rejection retains ownership through Rejected. |
| Connected | One established Connection and one non-null Listener | Incoming connections enter directly. Connected runs first with both Stream directions open. Ownership continues through Closed. |

[Connection_State](../../../source/network-connections.ads) tracks transport independently. Released means the descriptor has closed and terminal delivery is due. Keep the slot occupied through terminal delivery even as transport reaches Closed. Free the Listener once before reuse. Shutdown visits each slot once, closes held sockets, frees each owned callback object once and leaves the Manager ready for reinitialization (AC-12–14).

### Endpoints, callbacks and errors

| Value | Type or shape | Constraint and origin |
|---|---|---|
| Local endpoint | [Address](../../../source/network-addresses.ads) after parsing | Host is four octets in 0 .. 255. Port is a Port_Number in 1 .. 65_535. Apply the client numeric IPv4 grammar before checking capacity (AC-02, SAD §6.4). |
| Factory inputs | Remote IPv4 address, remote port and application Context | Pass the accepted peer endpoint once after successful Adopt. Context belongs to the application. The private Address representation does not prescribe the public signature (AC-06). |
| Factory result | Listener_Access | Fresh and non-null for each admission. Install with the adopted Connection. Null violates the factory contract (spec §1). |
| Listen outcome | [Optional_Error](../../../source/network-errors.ads) | Value exists only when Is_Error is true. Any failure preserves caller ownership, leaves no new slot or socket and invokes no callback (AC-01–05). |
| Accept_Failed input | Error | Kind is Error_Kind. Code is Operating_System_Code in 0 .. 2**31 - 1. Notify only the corresponding Server_Listener (AC-09–10). |

Invalid_Address and local Resources_Exhausted carry zero. Preserve kernel codes, including resource failures. Add Address_In_Use for EADDRINUSE in the shared converter for both directions (ADR-0006).

The private listening socket uses level-triggered input. Attempt one non-blocking accept per ready listening socket per wait. Would-block ends the attempt silently. Report actual accept errors. At capacity, close the excess descriptor before reporting Resources_Exhausted. Otherwise Adopt registers the descriptor for edge-triggered connection events and closes it on registration failure before notification. None of these failure paths calls the factory (ADRs 0002–0004, SAD §§6.1–6.2).

## Indexes

| Access path | Query it serves |
|---|---|
| Slots indexed by Poll_Event.Slot | Resolve readiness to the current registration (SAD §6.1). |
| Bounded scan of Slots by Kind | Find Available capacity for Listen, Connect or admission and enumerate owned resources at Shutdown (SAD §§6.2–6.4). |

Neither operation queries persistent storage. There are no database indexes, keys, migrations or seeds.

## Test fixtures

Use loopback sockets and application-owned test Context values for overload recovery, callback ordering and byte-for-byte echo through half-close. Run the existing client scenarios unchanged (SAD §§6.2, 6.5–6.6). These scenarios need no stored fixtures.
