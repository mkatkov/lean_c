import LeanC.Clight.Scalar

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

/-- The conversion at the byte store preserves this particular payload for
every input, by the same narrowing law as an explicit byte cast. -/
theorem payload_narrow_exact (n : Input) :
    Model.wordValue (bindings n).lookup (CheckedScalar.ofI32 payload).narrow.tree.word =
      some ((n.val % 127 : Nat) : Int) := by
  apply (CheckedScalar.ofI32 payload).narrow_preserves n
  have := Nat.mod_lt n.val (by decide : 0 < 127)
  dsimp
  omega

end Examples.ClightAllocation
