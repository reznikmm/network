---
id: "T17"
title: "Report fatal echo server errors"
layer: "app"
deps: ["T14"]
acs: ["AC-17"]
dod: "Report the failing operation and code after cleanup and exit unsuccessfully on a busy port."
files_hint: ["examples/tcp_echo_server/smoke.py", "examples/tcp_echo_server/src/tcp_echo_server.adb"]
file: "docs/features/network-server/tasks/echo-errors.md"
status: "done"
step: "COMMIT"
---

# Report fatal echo server errors

Review R3. Report the failing operation and code after cleanup and exit unsuccessfully on a busy port.
