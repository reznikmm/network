#!/bin/sh
set -e
GUIDE_DIR=$(mktemp -d)
export GUIDE_DIR
trap 'rm -f "$GUIDE_DIR/migration.adb"; rmdir "$GUIDE_DIR"' EXIT
sed -n '/^```ada$/,/^```$/{ /^```/!p; }' README.md > "$GUIDE_DIR/migration.adb"
alr exec -- gprbuild -q -P testsuite/compile/checks.gpr -c protocol.ads
alr exec -- gprbuild -q -P testsuite/compile/checks.gpr network-query.adb
testsuite/.obj/checks/network-query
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
