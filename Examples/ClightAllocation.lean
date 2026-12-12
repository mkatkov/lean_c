import Examples.AllocationOperands
import RocqModels

namespace Examples.ClightAllocation

/-- This is also the static module imported by the Rocq program certificate. -/
def artifact : String := LeanC.Clight.allocationProgramSource

private def declarations : String := String.intercalate "\n" [
  s!"Definition count_word := \"{count.term.tree.word}\"%string.",
  s!"Definition byte_word := \"{payload.term.tree.word}\"%string.",
  ""]

set_option maxRecDepth 10000 in
/-- The public program in the shared module uses precisely the operands of
these Lean certificates. Rocq checks its definitional equality to the
proof-carrying Clight program separately in `published_correct`. -/
theorem shared_declarations :
    artifact.toList.reverse.take declarations.toList.length = declarations.toList.reverse := by
  rfl

end Examples.ClightAllocation
