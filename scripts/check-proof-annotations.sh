#!/usr/bin/env bash
#  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
#
#  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
#
#  Fails (printing file:line) when
#  - SPARK_Mode is switched off anywhere except the body of Network.Linux
#    (source/network-linux.adb), or
#  - a GNATprove annotation (pragma Annotate (GNATprove, ...) or the aspect
#    Annotate => (GNATprove, ...)) appears in source/ or in the example client.
#  Ada comments (from "--" to the end of line) are ignored. Run from any
#  directory. A pragma split so that "SPARK_Mode" and "Off" are on different
#  lines is not detected.

set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$root"

allowed_off="source/network-linux.adb"

files=()
while IFS= read -r file; do
   files+=("$file")
done < <(find source testsuite/src -type f \
   \( -path 'source/*' -o -name 'example_clients.ad?' \) \
   \( -name '*.ads' -o -name '*.adb' -o -name '*.ada' \) | LC_ALL=C sort)

if [ "${#files[@]}" -eq 0 ]; then
   echo "error: no Ada sources found under $root/source" >&2
   exit 2
fi

status=0

#  scan <message> <extended regex> <allowed file or empty>
scan () {
   local message="$1" pattern="$2" allowed="$3" hits
   hits="$(PATTERN="$pattern" awk -v allowed="$allowed" '
      BEGIN { pattern = ENVIRON["PATTERN"] }
      FILENAME != allowed {
         line = $0
         sub(/--.*/, "", line)
         if (tolower(line) ~ pattern) { print FILENAME ":" FNR ": " $0 }
      }' "${files[@]}")"
   if [ -n "$hits" ]; then
      echo "error: $message" >&2
      echo "$hits" >&2
      status=1
   fi
}

scan "SPARK_Mode is off outside $allowed_off" \
   'spark_mode[[:space:]]*(=>|\()[[:space:]]*off([^a-z0-9_]|$)' "$allowed_off"

scan "GNATprove annotation (proof justification) is not allowed" \
   'annotate[[:space:]]*(\(|=>)[[:space:]]*\(?[[:space:]]*gnatprove' ""

if [ "$status" -eq 0 ]; then
   echo "ok: ${#files[@]} files scanned, no SPARK_Mode off outside $allowed_off, no GNATprove annotations"
fi

exit "$status"
