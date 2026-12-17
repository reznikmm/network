---
status: Draft
owner: "Backend Lead"
reviewers: []
updated_at: "2026-12-17"
feature_size: "M"
---

# API sync report — split-stream-listener

The [specification](../spec.md), [model](../data-model.md) and all four [runtime flows](../sad.md#6-runtime-view) are present. The declared library-sdk surface uses [Ada signatures](public-api.md) and [in-process events](events.md). This check compares the target contract with its inputs. The current Manager source still inherits stream primitives and uses Create_Listener. Existing task excerpts also describe the previous design. Reconcile those consumers before implementation.

## Bidirectional coverage

| Story | Criteria | Operations and outcomes | SAD §6 flow |
|---|---|---|---|
| US-01 | AC-01 | Five stream primitives, two Boolean flags | Established stream and half-close |
| US-02 | AC-02, AC-03, AC-04 | Input_Failed and Output_Failed precede their own closures. Shared and distinct causes stay isolated by connection. Clean ends skip diagnostics. | Established stream and half-close, including accompanying text |
| US-03 | AC-05, AC-06, AC-06a | Connect retains the owner for optional Free or transfers it for Connected, transport Rejected or pending cancellation by Shutdown | Outgoing startup and cancellation |
| US-04 | AC-07, AC-07a | Accepted then Connected, or Accept_Failed for acceptance, registration or capacity failure | Incoming admission |
| US-03, US-04 | AC-08, AC-08a | Either closure first, opposite readiness until closure, Closed then Disconnected then ordered release | Established stream and half-close |
| US-03, US-04 | AC-08b | Process_Events returns before Shutdown drains pending events without duplication | Application-driven shutdown |
| US-05 | AC-09, AC-10 | All twelve primitives, three typed boundaries, no diagnostic getter, migrated examples and tests | Static checks in SAD §10 and specification §5 |

## Field origins

Model section names refer to data-model.md. Managers denotes the [existing Manager spec](../../../../source/network-generic_managers.ads) for preserved profiles. ADR-0004 supplies the shared Context, ADR-0007 replaces both Last_Error views and Current_Error with direct diagnostics. ADR-0008 supersedes the inherited role and replaces Create_Listener with Accepted. The model specifies the stream owner type and transfer. Its Ada name and parameter position follow the existing factory convention.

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
| Connected.Listener | Manager and Slot, ADR-0008. Stream_Listener_Access naming follows Connection_Listener_Access | medium |
| Rejected.Self | Listener roles and transfers | high |
| Rejected.Error | Listener roles and transfers | high |
| Rejected.Context | Listener roles and transfers and ADR-0004 | high |
| Input_Failed.Self | Listener roles and transfers, ADR-0007 and ADR-0008 | high |
| Input_Failed.Error | Listener roles and transfers, ADR-0007 and ADR-0008 | high |
| Input_Failed.Context | Listener roles and transfers, ADR-0007 and ADR-0008 | high |
| Output_Failed.Self | Listener roles and transfers, ADR-0007 and ADR-0008 | high |
| Output_Failed.Error | Listener roles and transfers, ADR-0007 and ADR-0008 | high |
| Output_Failed.Context | Listener roles and transfers, ADR-0007 and ADR-0008 | high |
| Disconnected.Self | Listener roles and transfers, ADR-0007 and ADR-0008 | high |
| Disconnected.Context | Listener roles and transfers, ADR-0007 and ADR-0008 | high |
| Connect.Self | Managers.Connect | high |
| Connect.Address | Managers.Connect | high |
| Connect.Listener | Listener roles and transfers and Manager and Slot | high |
| Connect.Error | Managers.Connect and Error values and visibility | high |
| Accepted.Self | Listener roles and transfers | high |
| Accepted.Remote_Address | Listener roles and transfers | high |
| Accepted.Remote_Port | Listener roles and transfers | high |
| Accepted.Context | Listener roles and transfers and ADR-0004 | high |
| Accepted.Listener | Listener roles and transfers and Manager and Slot | high |
| Accept_Failed.Self | Managers.Accept_Failed | high |
| Accept_Failed.Error | Managers.Accept_Failed | high |
| Accept_Failed.Context | Listener roles and transfers and ADR-0004 | high |
| Process_Events.Self | Managers.Process_Events | high |
| Process_Events.Context | Listener roles and transfers and ADR-0004 | high |
| Process_Events.Timeout | Managers.Process_Events | high |
| Shutdown.Self | Managers.Shutdown | high |
| Shutdown.Context | Listener roles and transfers and ADR-0004 | high |
| Free.X | Managers.Free and Slot.Listener after the role split | high |
| Optional_Error.Is_Error | Error values and visibility and Network.Errors | high |
| Optional_Error.Value | Error values and visibility and Network.Errors | high |
| Error.Kind | Error values and visibility and Network.Errors | high |
| Error.Code | Error values and visibility and Network.Errors | high |

## Drift checks

- [x] Profiles match the model's callback data, borrowing and ownership boundaries.
- [x] Kinds, discriminant, code range and No_Error match [Network.Errors](../../../../source/network-errors.ads). Shutdown uses Other with zero.
- [x] Direction guards, non-null transfers, unconstrained result and peer ranges match the model and retained Manager constraints.
- [x] All four flows and all 14 criteria map to operations or static checks. Every alternative has an outcome, including registration failure, exhausted capacity and pending cancellation.

GNAT checked the documented listener package and Manager excerpt with the existing context clauses, Manager declarations and private section in a temporary copy. Runtime scenarios, negative clients and example builds remain implementation checks.
