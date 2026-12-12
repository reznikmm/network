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
#  - the example client has an exception handler (spec AC-13).
#  Ada comments (from "--" to the end of line) are ignored, and a construct
#  may be split over several lines. The scanned tree is the repository, or
#  the directory given as the only argument.

set -euo pipefail

root="${1:-$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)}"
cd "$root"

allowed_off="source/network-linux.adb"
client_pattern='example_clients.ad?'

files=()
while IFS= read -r file; do
   files+=("$file")
done < <(find source testsuite/src -type f \
   \( -path 'source/*' -o -name 'example_clients.ad?' \
      -o -name 'stream_usage_proof.ad?' \) \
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

scan "the example client must not handle exceptions (spec AC-13)" \
   '\bexception\b' "" "$client_pattern"

#  Every library unit except the trusted body states its SPARK_Mode
missing=0
for file in "${files[@]}"; do
   case "$file" in
      source/*)
         if [ "$file" != "$allowed_off" ] \
            && ! sed 's/--.*//' "$file" | grep -qi 'spark_mode'
         then
            [ "$missing" -eq 0 ] \
               && echo "error: unit without SPARK_Mode is left out of proof" >&2
            echo "$file:1: no SPARK_Mode" >&2
            missing=1
            status=1
         fi
         ;;
   esac
done

if [ "$status" -eq 0 ]; then
   echo "ok: ${#files[@]} files scanned, every library unit in SPARK except" \
      "$allowed_off, no proof annotations, assumptions or GNATprove" \
      "warning switches, no exception handler in the example client"
fi

exit "$status"
