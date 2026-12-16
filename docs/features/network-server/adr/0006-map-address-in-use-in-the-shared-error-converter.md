---
status: Accepted
owner: "Max Reznik"
reviewers: []
updated_at: "2026-12-16"
feature_size: "M"
ticket: "network-server"
---

# 0006 — Map address in use in the shared error converter

## Context

Listen must distinguish a busy endpoint from other failures. Network.Linux.To_Error currently maps EADDRINUSE to Other. The same operating system code can also occur during Connect.

## Decision drivers

- Return Address_In_Use with the original code for an occupied endpoint (AC-03).
- Keep existing client scenarios passing (AC-16) and preserve the shared error convention (§2).

## Considered options

1. Map EADDRINUSE in Network.Linux.To_Error for every operation.
2. Special-case the code during Listen to preserve the previous Connect classification.
3. Select a conversion function per operation to support context-specific classifications.

## Decision outcome

Choose option 1. Extend Network.Errors.Error_Kind and its English Description. Map EADDRINUSE to Address_In_Use centrally and retain the original code. Keep all other mappings unchanged.

## Consequences

- **Positive.** The same kernel code has one meaning throughout the library.
- **Negative.** Clients previously observing Other for EADDRINUSE will see Address_In_Use. Exhaustive case statements over Error_Kind may need a new branch.
- **Neutral.** Shutdown still reports Other with code zero for a pending outgoing attempt. Verify the shared converter directly and run the unchanged client scenarios.

## Links

- [Specification](../spec.md) US-01, US-06
- [SAD §8](../sad.md#8-crosscutting-concepts)
- [Client error conventions](../../network-spark/sad.md#8-crosscutting-concepts)
