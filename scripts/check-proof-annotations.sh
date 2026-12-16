#!/usr/bin/env bash
#  SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
#
#  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
#
#  Fails (printing file:line) when anything takes library code or the proved
#  testsuite clients out of proof (spec AC-13, AC-14, N1, N2):
#  - SPARK_Mode is switched off anywhere except the body of Network.Linux
#    (source/network-linux.adb);
#  - a unit in source/ other than that body has no SPARK_Mode at all, which
#    leaves it out of the analysis just as SPARK_Mode => Off would;
#  - a GNATprove annotation (pragma Annotate (GNATprove, ...) or the aspect
#    Annotate => (GNATprove, ...)), a pragma Assume, or a pragma
#    Warnings (GNATprove, ...) appears in source/ or in a proved client;
#  - a pragma Warnings (Off ...) appears in source/ or in a proved client,
#    since it silences GNATprove warnings too; the only exceptions are the
#    two System.OS_Constants warnings in source/network-linux.ads;
#  - a proved client (example_clients.ad?, stream_usage_proof.ad?) has no
#    SPARK_Mode, which leaves it out of the analysis;
#  - the example client has an exception handler (spec AC-13).
#  Ada comments (from "--" to the end of line) are ignored, and a construct
#  may be split over several lines. The scanned tree is the repository, or
#  the directory given as the only argument.

set -euo pipefail

root="${1:-$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)}"
cd "$root"

allowed_off="source/network-linux.adb"
allowed_warnings_file="source/network-linux.ads"
client_pattern='example_clients.ad?'

files=()
while IFS= read -r file; do
   files+=("$file")
done < <(find source testsuite/src examples/tcp_echo_server/src -type f \
   \( -path 'source/*' -o -name 'example_clients.ad?' \
      -o -path 'examples/tcp_echo_server/src/*' -o -name 'stream_usage_proof.ad?' \) \
   \( -name '*.ads' -o -name '*.adb' -o -name '*.ada' \) | LC_ALL=C sort)

if [ "${#files[@]}" -eq 0 ]; then
   echo "error: no Ada sources found under $root/source" >&2
   exit 2
fi

status=0

#  scan <message> <Perl regex, matched case-insensitively across lines>
#       <file glob the check skips, or empty> <file glob the check is
#       limited to, or empty>
scan () {
   local message="$1" pattern="$2" skip="$3" only="$4" hits
   hits="$(PATTERN="$pattern" SKIP="$skip" ONLY="$only" perl -e '
      use strict;
      use warnings;
      my ($pattern, $skip, $only) = @ENV{qw(PATTERN SKIP ONLY)};
      sub glob_match {
         my ($name, $glob) = @_;
         (my $regex = quotemeta $glob) =~ s/\\\?/./g;
         return $name =~ /\A$regex\z/ || $name =~ m{/$regex\z};
      }
      for my $file (@ARGV) {
         next if $skip ne "" && glob_match($file, $skip);
         next if $only ne "" && !glob_match($file, $only);
         open my $in, "<", $file or die "$file: $!\n";
         my @lines = <$in>;
         close $in;
         s/--.*// for @lines;
         my $text = join "", @lines;
         while ($text =~ /$pattern/gi) {
            my $line = 1 + (substr($text, 0, $-[0]) =~ tr/\n//);
            (my $found = $&) =~ s/\s+/ /g;
            print "$file:$line: $found\n";
         }
      }' "${files[@]}")"
   if [ -n "$hits" ]; then
      echo "error: $message" >&2
      echo "$hits" >&2
      status=1
   fi
}

scan "SPARK_Mode is off outside $allowed_off" \
   '\bspark_mode\s*(=>|\()\s*off\b' "$allowed_off" ""

scan "GNATprove annotation (proof justification) is not allowed" \
   '\bannotate\s*(\(|=>)\s*\(?\s*gnatprove\b' "" ""

scan "pragma Assume (unproved fact) is not allowed" \
   '\bpragma\s+assume\b' "" ""

scan "pragma Warnings (GNATprove, ...) is not allowed" \
   '\bwarnings\s*\(\s*gnatprove\b' "" ""

scan "pragma Warnings (Off ...) is not allowed" \
   '\bpragma\s+warnings\s*\(\s*off\b' "$allowed_warnings_file" ""

#  The two warnings the trusted specification silences on purpose, around
#  "with System.OS_Constants" (ADR-0003); any other one is rejected
scan "pragma Warnings (Off ...) is not allowed" \
   '\bpragma\s+warnings\s*\(\s*off\b(?!\s*,\s*"(?:\* is an internal GNAT unit|use of this unit is non-portable\*)"\s*\))' \
   "" "$allowed_warnings_file"

scan "the example client must not handle exceptions (spec AC-13)" \
   '\bexception\b' "" "$client_pattern"

#  Every library unit except the trusted body, and every proved client,
#  states its SPARK_Mode. grep reads a process substitution, not a pipe:
#  with pipefail, sed could die of SIGPIPE when grep -q stops at the first
#  match, and the unit would be reported as having no SPARK_Mode.
missing=0
for file in "${files[@]}"; do
   if [ "$file" != "$allowed_off" ] \
      && ! grep -qi 'spark_mode' <(sed 's/--.*//' "$file")
   then
      [ "$missing" -eq 0 ] \
         && echo "error: unit without SPARK_Mode is left out of proof" >&2
      echo "$file:1: no SPARK_Mode" >&2
      missing=1
      status=1
   fi
done

if [ "$status" -eq 0 ]; then
   echo "ok: ${#files[@]} files scanned, SPARK_Mode in every unit except" \
      "$allowed_off (proved clients and server included), no proof annotations," \
      "assumptions, GNATprove warning switches or pragma Warnings (Off)" \
      "beyond the System.OS_Constants pair, no exception handler in the" \
      "example client"
fi

exit "$status"
