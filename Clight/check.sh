#!/bin/sh
set -eu
cd "$(dirname "$0")/.."
if [ "$#" -ne 1 ]; then
  echo "Generate and check the program with lake -q exe emitClightAllocation." >&2
  exit 2
fi
out=.lake/build
mkdir -p "$out"
stage=$(mktemp -d "$out/clight-check.XXXXXX")
trap 'rm -rf "$stage"' EXIT
trap 'exit 1' HUP INT TERM
cp Clight/Execution.v Clight/AllocationProof.v "$stage/"
cat Clight/AllocationProgram.v > "$stage/AllocationArtifact.v"
printf '%s\n' "$1" >> "$stage/AllocationArtifact.v"
(
  cd "$stage"
  for unit in AllocationArtifact Execution AllocationProof; do
    rocq compile -q -Q . LeanCProof "$unit.v"
  done
)
# Publish the term only after the target proof has checked. Parallel checks
# have separate build directories and replace the artifact atomically.
mv -f "$stage/AllocationArtifact.v" "$out/AllocationArtifact.v"
echo "Checked CompCert Clight program: $out/AllocationArtifact.v"
