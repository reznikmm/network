---
status: Draft
feature_size: M
updated_at: "2026-12-16"
---

# API sync report — network-server

The [SAD](../sad.md) declares library-sdk. The [public API](public-api.md) covers in-process callbacks directly, as in the [client contract](../../network-spark/contracts/public-api.md). No independent messages, retry queue, dead-letter channel or HTTP operations exist.

## Field origins

Model refers to the [in-memory model](../data-model.md). Manager and Errors refer to the existing [generic package](../../../../source/network-generic_managers.ads) and [error types](../../../../source/network-errors.ads). High confidence indicates a direct constraint or existing declaration. Medium identifies a proposed Ada representation for a required value.

| Path | Origin | Confidence |
|---|---|---|
| Manager.Capacity | Model, Manager and registrations, shared Positive bound | High |
| Listen.Self | Manager.Connect, Open_Manager and AC-01 | High |
| Listen.Address | Manager.Connect String, model local endpoint and client AC-02 | High |
| Listen.Server | Model Listening ownership, AC-01/04/13, access type follows Listener_Access | Medium |
| Listen.Error | Model Listen outcome, Manager.Connect unconstrained Optional_Error | High |
| Listen.Error.Is_Error | Errors.Optional_Error discriminant | High |
| Listen.Error.Value | Errors.Optional_Error true variant only | High |
| Listen.Error.Value.Kind | Model endpoint errors and ADR-0006 | High |
| Listen.Error.Value.Code | Model kernel code or local zero, Errors.Operating_System_Code | High |
| Create_Listener.Self | Model Listening owner and AC-06, limited interface follows Listener | Medium |
| Create_Listener.Remote_Address | Model factory inputs and private Address.Host, proposed public four-octet array | Medium |
| Create_Listener.Remote_Port | Model factory inputs and private Address.Port, proposed public range 1 .. 65_535 | Medium |
| Create_Listener.Context | AC-06 and Manager.Connected mutable generic Context | High |
| Create_Listener.Listener | Model factory result, fresh non-null Listener_Access, proposed out parameter | Medium |
| Accept_Failed.Self | Model Listening owner, AC-09/10 | High |
| Accept_Failed.Error | Model Accept_Failed input, Errors.Error | High |
| Accept_Failed.Error.Kind | Errors.Error_Kind and ADR-0006 | High |
| Accept_Failed.Error.Code | Model Operating_System_Code in 0 .. 2**31 - 1 | High |
| Accept_Failed.Context | Root glossary Context and Manager.Rejected | High |

Existing Connect, Process_Events, Shutdown, Initialize, Listener and Stream profiles remain as declared. Create_Listener names the factory in SAD §6.1. The private Address type stays internal.

## Coverage in both directions

Each row links [stories and criteria](../spec.md) to an observable outcome. The final two rows are verification obligations on the same API.

| Story | Criteria | SAD flow | Contract outcome |
|---|---|---|---|
| US-01 | AC-01, AC-13 | §6.4 success | Listen clears the owning reference after registration |
| US-01 | AC-02, AC-03, AC-04 | §6.4 invalid, occupied, other setup failure and full | Listen error table and complete rollback |
| US-04 | AC-05 | §6.4 repeated registration | Two listeners consume two slots, third fails at capacity |
| US-02 | AC-06, AC-07 | §6.1 | Create_Listener after Adopt, then Connected with both directions open |
| US-02 | AC-08 | §6.5 | Readiness, partial transfers, independent end events and final Closed |
| US-03 | AC-09, AC-10 | §6.2 | Silent empty queue, Accept_Failed on accept error, overload or registration failure, later admission succeeds |
| US-04 | AC-11, AC-12 | §§6.1–6.3 | Shared Process_Events, sequential callbacks through Shutdown |
| US-05 | AC-14 | §6.3 | Shutdown handles listening, connecting, connected and available slots, then permits Initialize |
| US-04 | AC-15 | §6.5 | Loopback echo preserves bytes through half-close |
| US-06 | AC-16 | §6.6 | Original client expectations must pass. Unexpected outcomes fail the regression run. |
| US-06 | AC-17 | §6.6 static verification | Library and echo example each require zero unproved runtime checks at Silver. |

## Drift checklist

- [x] Ownership and data match the model. Private slots, descriptors and Adopt remain internal.
- [x] Invalid_Address and Resources_Exhausted exist in Errors. Address_In_Use is the planned addition required by ADR-0006 and AC-03. Its declaration, Description and converter mapping remain implementation work.
- [x] Endpoint grammar matches [Parse](../../../../source/network-addresses.ads). Validation precedes capacity checks. Kernel codes survive conversion.
- [x] All six flows and every alternative above have a contract outcome or verification obligation. AC-13 follows from clearing Server. No separate authorization operation is needed.

No unresolved upstream gaps. GNAT checked the declaration fragment in a temporary copy of the Manager specification. Runtime scenarios and Silver proof remain pending implementation.
