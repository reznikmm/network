# Data model audit — network-server

2026-12-16 · M · standard · library-sdk

## Scope and evidence

[Specification §5](../spec.md), [SAD §§4–6 and 8](../sad.md) and accepted ADRs 0001–0006 describe process-local ownership. No sequence reads or writes durable records. The repository has no docs/architecture-map.md, live migrations directory or tracked SQL files. The Ada package specifications and architecture agree on storage.

## Drift

The [model](../data-model.md) retains Manager.Capacity, Poll, Slots and Events, the Poll_Event fields, Address bounds and Error.Code range. Two implementation changes remain visible against the current client baseline.

- [Generic Managers](../../../../source/network-generic_managers.ads) currently pairs Listener and Connection in every slot. Allocation and Holds_Listeners must account for Listening even when there is no connection Listener. Use the four kinds in ADR-0001 and verify that a second allocation cannot overwrite a listening socket.
- [Errors](../../../../source/network-errors.ads) lacks Address_In_Use. Extend Error_Kind, its description and the shared conversion per ADR-0006. Verify that both directions preserve the kernel code.

These are planned Ada changes. No persistent field mappings exist to compare for missing fields, missing columns, type or nullability mismatches. No corrective SQL is needed.

## Migration and self-check results

| Check | Result |
|---|---|
| Naming | Existing Ada identifiers preserved. New concepts follow the SAD and ADRs. |
| Rollback | Zero staged pairs and zero DDL changes. No rollback required. |
| Foreign key indexes | No foreign keys or database queries. Slot access paths documented. |
| Conventions | In-memory storage only. No deviations, schema breaking changes, seeds or unresolved model placeholders. |

No migration files were staged or written to the live tree. There is no naming sequence to reserve and nothing for implement to promote. The ER diagram received structural validation because mmdc was unavailable.

Next stage is `/sdd:api network-server` for the new public library interface.
