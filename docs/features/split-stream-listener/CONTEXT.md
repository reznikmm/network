---
status: Living
updated_at: "2026-12-16"
---

# Domain Context — split-stream-listener

## Glossary

- Connection_Listener — a Stream_Listener that additionally receives Connected on establishment and Rejected on an unsuccessful outgoing attempt.
- Last_Error — a concrete transport stream's report of the current failed direction's cause during its closure callback, with no error reported during any other valid query.
- Optional_Error — the current transport's choice between No_Error and a failure carrying an Error kind and the original operating-system code.
- Stream_Listener — a Listener for Can_Read, Can_Write, Input_Closed, Output_Closed and Closed that requires no connection events or transport diagnostics.
