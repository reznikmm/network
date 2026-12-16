# Data model audit — split-stream-listener

Reviewed the [in-memory model](../data-model.md) against [specification §5](../spec.md), [architecture §§4–8](../sad.md) and accepted ADRs 0001–0005. The declared surface is library-sdk. The architecture map is absent. The Ada declarations and the existing network-server model corroborate the in-process design.

## Drift

| Source under source/ | Existing declaration | Planned change |
|---|---|---|
| network-generic_managers.ads | Context formal, Listener, Listener_Access and Optional_Error closure arguments | Share the Generic_Listeners instance, split the roles and use Boolean closure flags. Require Connection_Listener_Access at Connect, Create_Listener and Slot.Listener. Keep the server access type and slot predicates. |
| network-connections.ads | Connection extends the general stream. Connection_Data holds Rejection, Input_End and Output_End. | Implement TCP.Stream and add Current_Error with default No_Error. Preserve pending causes across publication and cleanup. |
| network-errors.ads | Discriminated Optional_Error, eight Error_Kind values and bounded code | Reuse unchanged. |

Generic_Listeners and TCP are planned packages. These differences are implementation work. There are no relational fields or columns to reconcile for type, presence or nullability and no drift SQL to propose.

## Structural checks

| Check | Result |
|---|---|
| Naming | Pass. Existing Ada names and accepted ADR names match the model. |
| Down reversibility | Pass. Zero DDL operations in either direction. |
| Foreign key indexes | Pass. Zero foreign keys. Both sequence lookups use direct access. |
| Convention adherence | Pass. No migration tree or SQL files found. No new persistence mechanism or convention deviations. |

No migrations are staged or live for this feature. There is no numbering convention, promotion step, backfill or database rollback. The breaking Ada change requires rebuilding applications with the library. Roll back both revisions together. No unresolved model decisions remain.

Next stage is `/sdd:api split-stream-listener`.
