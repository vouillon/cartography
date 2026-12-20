#!/bin/sh
# Emit dune rules that check the formatting of every .rs file of a cargo
# workspace, the same way dune checks OCaml files: rustfmt's output goes
# to a build target, and a (diff) attached to the fmt alias compares it
# to the source. `dune build @fmt` shows the diff; `dune fmt` or
# `dune promote` writes the formatted file back to the source tree.
#
# Usage: gen_rules.sh EDITION DIR...
#
# Run from a directory that is a sibling of the one including the rules
# (see the dune files of the Rust workspaces): DIRs are relative to the
# workspace root, which is `..` both here and for the generated rules.
set -eu
edition=$1
shift
for dir in "$@"; do
  find "../$dir" -name '*.rs' -type f
done | LC_ALL=C sort | while read -r src; do
  # ../cch/src/lib.rs -> cch__src__lib.rs.fmt (one flat target directory)
  target=$(printf '%s' "${src#../}" | sed 's|/|__|g').fmt
  cat <<EOF
(rule
 (with-stdout-to
  $target
  (with-stdin-from
   $src
   (run rustfmt --edition $edition --emit stdout))))

(rule
 (alias fmt)
 (action
  (diff $src $target)))

EOF
done
