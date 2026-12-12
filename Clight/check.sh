#!/bin/sh
set -eu
cd "$(dirname "$0")/.."
case "$#:${1-}" in
  0:) mode=proof ;;
  3:--export|4:--export|5:--export|6:--export) mode=export ;;
  *) echo "Use sh Clight/check.sh to build the proof, or lake exe emitClightAllocation to export." >&2; exit 2 ;;
esac

out=.lake/build
library="$out/clight-library"
mkdir -p "$library"
stage=$(mktemp -d "$library/build.XXXXXXXX")
trap 'if [ -n "$stage" ]; then rm -rf "$stage"; fi' EXIT
trap 'exit 1' HUP INT TERM
units="AllocationProgram I32Model IntegerModel CertifiedExpr Execution I32Lowering IntegerValues IntegerArithmetic IntegerDivision IntegerBitwise IntegerComparison IntegerShift IntegerConversions FloatModel FloatLiteral FloatInteger FloatExpr FloatToInteger FloatFormat FloatUnary FloatComparison FloatArithmetic FloatDivision ScalarExpr ObjectModel StaticLiterals LocalObjects CompositeFields NestedFields ObjectExpr AggregateExpr CompositeDeclarations FieldReads FieldUpdates AllocationProof"
for unit in $units; do cp "Clight/$unit.v" "$stage/"; done
if [ "$mode" = export ]; then
  # The executable embeds the source used by the Lean kernel. Refuse a stale
  # executable before it can publish a different revision of the program.
  if ! printf '%s' "$2" | cmp -s - "$stage/AllocationProgram.v"; then
    echo "The Lean executable and the Rocq program source differ. Rebuild the Lean module." >&2
    exit 1
  fi
  if ! printf '%s' "$3" | cmp -s - "$stage/I32Model.v"; then
    echo "The Lean and Rocq signed-I32 models differ. Rebuild the Lean module." >&2
    exit 1
  fi
  if [ "$#" -ge 4 ] && ! printf '%s' "$4" | cmp -s - "$stage/IntegerModel.v"; then
    echo "The Lean and Rocq integer models differ. Rebuild the Lean module." >&2
    exit 1
  fi
  if [ "$#" -ge 5 ] && ! printf '%s' "$5" | cmp -s - "$stage/FloatModel.v"; then
    echo "The Lean and Rocq floating models differ. Rebuild the Lean module." >&2
    exit 1
  fi
  if [ "$#" -ge 6 ] && ! printf '%s' "$6" | cmp -s - "$stage/ObjectModel.v"; then
    echo "The Lean and Rocq object models differ. Rebuild the Lean module." >&2
    exit 1
  fi
fi

# Snapshot the complete proof sources, including the specification. The index
# names a completed immutable build, so concurrent exporters see one library.
(cd "$stage" && shasum -a 256 ./*.v) > "$stage/sources.sha256"
digest=$(shasum -a 256 "$stage/sources.sha256")
index="$library/${digest%% *}"
checked=
if [ -f "$index" ]; then checked="$library/$(cat "$index")"; fi
if [ "$mode" = proof ] || [ -z "$checked" ] || [ ! -f "$checked/AllocationProof.vo" ]; then
  (
    cd "$stage"
    for unit in $units; do rocq compile -q -Q . LeanCProof "$unit.v"; done
  )
  # An explicit proof build always uses the active Rocq installation. Reuse
  # the existing directory if its checked modules (including import digests)
  # agree. Keep earlier directories usable by clients that imported them.
  for unit in $units; do
    if [ -z "$checked" ] || ! cmp -s "$stage/$unit.vo" "$checked/$unit.vo"; then
      basename "$stage" > "$stage/location"
      checked=$stage
      stage=
      if ! mv -f "$checked/location" "$index"; then stage=$checked; exit 1; fi
      break
    fi
  done
fi

if [ "$mode" = proof ]; then
  echo "Checked Clight library: $checked"
else
  published=$(mktemp "$out/AllocationArtifact.XXXXXXXX")
  trap 'rm -f "$published"; if [ -n "$stage" ]; then rm -rf "$stage"; fi' EXIT
  cp "$checked/AllocationProgram.v" "$published"
  mv -f "$published" "$out/AllocationArtifact.v"
  echo "Exported certified Clight program: $out/AllocationArtifact.v"
fi
