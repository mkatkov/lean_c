import LeanC.Clight

namespace Examples.ClightAllocation
open LeanC LeanC.Clight

abbrev Scope := ScopedDraft [CInt32Type]
abbrev Input := { n : Nat // n ≤ 2147483647 }
def inputRef : CVarRef Scope CInt32Type := ⟨0, rfl⟩

private theorem fits (n : Input) (k : Nat) (h : k ≤ n.val) :
    intFits .I32 true (k : Int) = true := by
  have upper := n.property
  simp [intFits, intMinMax]
  omega

def bindings (n : Input) : I32Bindings Scope :=
  I32Bindings.empty.set inputRef n.val (fits n n.val (Nat.le_refl _))

def count : CheckedI32 bindings (fun n => (n.val : Int)) :=
  .temp inputRef (fun _ => rfl)

def payload : CheckedI32 bindings (fun n => ((n.val % 127 : Nat) : Int)) :=
  count.rem (.literal 127 rfl)
    (fun n => ⟨by decide, fits n _ (Nat.div_le_self n.val 127)⟩)

/-- This is also the static module imported by the Rocq program certificate. -/
def artifact : String := include_str "../Clight/AllocationProgram.v"

private def declarations : String := String.intercalate "\n" [
  s!"Definition count_expr : expr := {count.term.toClight}.",
  s!"Definition byte_expr : expr := {payload.term.toClight}.",
  "Definition prog : Clight.program := allocation_program count_expr byte_expr.", ""]

set_option maxRecDepth 10000 in
/-- The public program in the shared module uses precisely the operands of
these Lean certificates. Rocq checks its definitional equality to the
proof-carrying Clight program separately in `published_correct`. -/
theorem shared_declarations :
    artifact.toList.reverse.take declarations.toList.length = declarations.toList.reverse := by
  rfl

end Examples.ClightAllocation
