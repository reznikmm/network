---
status: Draft
owner: "Backend Lead"
reviewers: []
updated_at: "2026-12-16"
feature_size: "M"
---

# API sync report — split-stream-listener

The [specification](../spec.md), [model](../data-model.md) and all six [runtime flows](../sad.md#6-runtime-view) are present. The declared library-sdk surface uses [Ada signatures](public-api.md) and [in-process events](events.md). This check compares the target contract with its inputs. The implementation still uses the original Listener.

## Bidirectional coverage

| Story | Criteria | Operations and outcomes | SAD §6 flow |
|---|---|---|---|
| US-01 | AC-01 | Five abstract stream callbacks, two Boolean flags | Stream readiness and half-close |
| US-02 | AC-02 | Both Last_Error views, either failed direction first or last, saved copy after release | Failed direction before clean closure and Final failed output after clean input |
| US-02 | AC-03, AC-04 | Input_Closed and Output_Closed share a cause. Last_Error isolates affected and healthy streams and clears between calls to listeners. | Shared failure and diagnostic isolation |
| US-03 | AC-05, AC-06, AC-06a | Connect retains ownership on immediate failure or transfers it for Connected, original Rejected or Shutdown cancellation | Outgoing startup and cancellation |
| US-04 | AC-07 | Create_Listener transfers each product before Connected | Incoming connection and listener transfer |
| US-03, US-04 | AC-08, AC-08a | Process_Events dispatches either readiness event, either closure first, remaining readiness and terminal Closed | Stream readiness and half-close, plus both failure orders |
| US-05 | AC-09, AC-10 | Both ownership boundaries reject stream-only types. Both setup overrides required. Migrate generic instances, Free and factory overrides including Accept_Failed. | Compile and regression checks outside runtime flows |

## Field origins

Model section names refer to data-model.md. Managers denotes the [existing Manager spec](../../../../source/network-generic_managers.ads) for preserved profiles. ADR-0004 supplies the shared Context, ADR-0002 the role split and ADR-0005 the typed owner.

| Operation.field | Origin | Confidence |
|---|---|---|
| Can_Read.Self | Listener roles and transfers | high |
| Can_Read.Stream | Listener roles and transfers | high |
| Can_Read.Context | Listener roles and transfers and ADR-0004 | high |
| Can_Write.Self | Listener roles and transfers | high |
| Can_Write.Stream | Listener roles and transfers | high |
| Can_Write.Context | Listener roles and transfers and ADR-0004 | high |
| Input_Closed.Self | Listener roles and transfers | high |
| Input_Closed.Stream | Listener roles and transfers | high |
| Input_Closed.Error | Listener roles and transfers | high |
| Input_Closed.Context | Listener roles and transfers and ADR-0004 | high |
| Output_Closed.Self | Listener roles and transfers | high |
| Output_Closed.Stream | Listener roles and transfers | high |
| Output_Closed.Error | Listener roles and transfers | high |
| Output_Closed.Context | Listener roles and transfers and ADR-0004 | high |
| Closed.Self | Listener roles and transfers | high |
| Closed.Context | Listener roles and transfers and ADR-0004 | high |
| Connected.Self | Listener roles and transfers | high |
| Connected.Stream | Listener roles and transfers | high |
| Connected.Context | Listener roles and transfers and ADR-0004 | high |
| Rejected.Self | Listener roles and transfers | high |
| Rejected.Error | Listener roles and transfers | high |
| Rejected.Context | Listener roles and transfers and ADR-0004 | high |
| Connect.Self | Managers.Connect | high |
| Connect.Address | Listener roles and transfers | high |
| Connect.Listener | Listener roles and transfers and Manager and Slot | high |
| Connect.Error | Listener roles and transfers | high |
| Create_Listener.Self | Listener roles and transfers | high |
| Create_Listener.Remote_Address | Listener roles and transfers | high |
| Create_Listener.Remote_Port | Listener roles and transfers | high |
| Create_Listener.Context | Listener roles and transfers and ADR-0004 | high |
| Create_Listener.Listener | Listener roles and transfers and Manager and Slot | high |
| Accept_Failed.Self | Managers.Accept_Failed | high |
| Accept_Failed.Error | Managers.Accept_Failed | high |
| Accept_Failed.Context | Listener roles and transfers and ADR-0004 | high |
| Process_Events.Self | Managers.Process_Events | high |
| Process_Events.Context | Listener roles and transfers and ADR-0004 | high |
| Process_Events.Timeout | Managers.Process_Events | high |
| Shutdown.Self | Managers.Shutdown | high |
| Shutdown.Context | Listener roles and transfers and ADR-0004 | high |
| Last_Error (general).Self | ADR-0001 and Connection and Connection_Data | high |
| Last_Error (general).result | Error values and visibility, Current_Error under ADR-0003 | high |
| Last_Error (TCP).Self | ADR-0001 and Connection and Connection_Data | high |
| Last_Error (TCP).result | Error values and visibility, Current_Error under ADR-0003 | high |
| Free.X | Managers.Free and Slot.Listener after the role split | high |
| Optional_Error.Is_Error | Error values and visibility and Network.Errors | high |
| Optional_Error.Value | Error values and visibility and Network.Errors | high |
| Error.Kind | Error values and visibility and Network.Errors | high |
| Error.Code | Error values and visibility and Network.Errors | high |

## Drift checks

- [x] Profiles match the model's callback data, borrowing and ownership boundaries.
- [x] Kinds, discriminant, code range and No_Error match [Network.Errors](../../../../source/network-errors.ads). Shutdown uses Other with zero.
- [x] Direction guards, non-null transfers, unconstrained result and peer ranges match the model and retained Manager constraints.
- [x] Every setup, readiness, closure and query branch maps to a documented outcome. All twelve criteria map back to operations. No unresolved sequence gaps.

GNAT checked the listener and TCP declarations and the Manager excerpt with temporary stand-ins for unchanged Manager state declarations. Runtime scenarios, negative clients and example builds remain implementation checks.
