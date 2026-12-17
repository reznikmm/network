# Data model audit — split-stream-listener

Reviewed the [model](../data-model.md) against [acceptance criteria](../spec.md#5-acceptance-criteria), [architecture §§4–9](../sad.md) and accepted ADRs 0004, 0006, 0007 and 0008. The library-sdk surface keeps all registration and diagnostic state in memory. The repository has no architecture map, SQL schema or migration tree.

## Drift

| Ada source | Current state and implementation work |
|---|---|
| network-generic_listeners.ads and network-generic_managers.ads | Keep the shared generic instance. Replace listener inheritance and Create_Listener with independent roles, Accepted and Accept_Failed. Add a distinct stream listener owner to the connection slot and retain both through Disconnected. |
| network-connections.ads | Keep Connection_Data.Input_End and Output_End. Consume each outcome locally through Take_Event. Replace the TCP stream parent with Network.Streams.Stream and remove Connection.Current_Error and the diagnostic getter. |
| network-errors.ads | Reuse Error and Optional_Error unchanged. |

These are Ada contract and ownership changes. No persistent fields or columns exist to compare for presence, type or nullability. No drift SQL is needed.

## Structural checks

| Check | Result |
|---|---|
| Naming | Pass. The model follows Ada and accepted interface names. The new stream owner is described by role without prescribing a private field name. |
| Down reversibility | Pass. Zero schema operations. |
| Foreign key indexes | Pass. Zero foreign keys. Slot and direction lookups use direct access. |
| Convention adherence | Pass. No persistence changes or deviations. |

The ER diagram passed structural lint. No migrations were staged or written to the live tree. There is no numbering convention or pair for implement to promote. No seeds, backfill, breaking schema changes or unresolved model decisions remain. Rebuild consumers with the changed library and roll back both together if necessary.

Run `$sdd-api split-stream-listener` next to reconcile the public signatures.
