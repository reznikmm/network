---
status: Living
updated_at: "2026-12-17"
---

# Domain Context — split-stream-listener

## Glossary

- Connection_Listener — an independent Listener for one outgoing attempt or accepted connection. Connected supplies its Stream_Listener. Rejected reports an unsuccessful outgoing attempt. Input_Failed and Output_Failed carry directional transport diagnostics. Disconnected signals the end of an established connection.
- Server_Listener — an independent Listener for a listening server. Accepted supplies a Connection_Listener for one incoming connection. Accept_Failed reports an acceptance error.
- Stream_Listener — an independent Listener for Can_Read, Can_Write, Input_Closed, Output_Closed and Closed. Each directional closure carries a Boolean error flag. The Stream_Listener receives no transport diagnostics.
