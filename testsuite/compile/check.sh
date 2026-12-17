#!/bin/sh
set -e
GUIDE_DIR=$(mktemp -d)
export GUIDE_DIR
trap 'rm -f "$GUIDE_DIR/migration.adb"; rmdir "$GUIDE_DIR"' EXIT
sed -n '/^```ada$/,/^```$/{ /^```/!p; }' README.md > "$GUIDE_DIR/migration.adb"
alr exec -- gprbuild -q -P testsuite/compile/checks.gpr -c protocol.ads
directory=testsuite/compile/connection_role
compile() {
    alr exec -- gprbuild -q -f -c -u -P testsuite/compile/checks.gpr "$1"
}
compile complete.adb
compile migration.adb
reject() {
    line=$(grep -n 'Expected error' "$directory/$1" | cut -d: -f1)
    if output=$(compile "$1" 2>&1) ||
       ! printf '%s\n' "$output" | grep -Ei "$1:$line:.*error:.*($2)"; then
        printf 'Unexpected result for %s\n%s\n' "$1" "$output" >&2
        exit 1
    fi
}
reject outgoing.adb 'Connection_Listener'
reject factory.adb 'Connection_Listener'
reject missing_connected.ads 'Connected" overridden'
reject missing_rejected.ads 'Rejected" overridden'
reject wrong_stream.adb 'Stream_Listener'
reject missing_input_failed.ads 'Input_Failed" overridden'
reject missing_output_failed.ads 'Output_Failed" overridden'
reject missing_disconnected.ads 'Disconnected" overridden'
reject missing_accept_failed.ads 'Accept_Failed" overridden'
reject missing_accepted.ads 'Accepted" overridden'
directory=testsuite/compile/stream_role
reject missing_can_read.ads 'Can_Read" overridden'
reject missing_can_write.ads 'Can_Write" overridden'
reject missing_input_closed.ads 'Input_Closed" overridden'
reject missing_output_closed.ads 'Output_Closed" overridden'
reject missing_closed.ads 'Closed" overridden'
if test -e source/network-tcp.ads ||
   grep -Ein 'Last_Error|Current_Error' source/*.ads source/network-connections.adb ||
   grep -Ein 'procedure[[:space:]]+(Failed|Stopped)\b' source/*.ads; then
    exit 1
fi
