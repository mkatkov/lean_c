import LeanC.Verification

namespace LeanC.Clight

/-- The arithmetic fragment lowered to CompCert temporaries and signed-int operators.
Slot zero maps to positive identifier one. -/
inductive I32 (Γ : Type u) [CContext Γ] where
  | temp (ref : CVarRef Γ CInt32Type)
  | literal (value : Int) (fits : intFits .I32 true value = true)
  | rem (left right : I32 Γ)

def I32.toExpr {Γ} [CContext Γ] : I32 Γ → CExpr Γ CInt32Type
  | .temp ref => .var ref
  | .literal value fits => .lit (.intLit .I32 true value rfl) fits
  | .rem left right => .binop CModOp.mod left.toExpr right.toExpr

/-- Serialize only constructors of upstream Clight. The target checker elaborates
this term and proves the evaluation and execution theorems on the resulting AST. -/
def I32.toClight {Γ} [CContext Γ] : I32 Γ → String
  | .temp ref => s!"(Etempvar {ref.toNat + 1}%positive tint)"
  | .literal value _ => s!"(Econst_int (Int.repr ({value})%Z) tint)"
  | .rem left right => s!"(Ebinop Omod {left.toClight} {right.toClight} tint)"

def allocationByte {Γ} [CContext Γ] (count : I32 Γ) : I32 Γ :=
  .rem count (.literal 127 rfl)

/-- The mathematical result of the same typed operands accepted by the target checker. -/
theorem allocationByte_evaluates {Γ} [CContext Γ] {env : I32Bindings Γ}
    (count : I32 Γ) {n : Nat} (input : I32EvaluatesIn env count.toExpr n) :
    I32EvaluatesIn env (allocationByte count).toExpr (n % 127 : Nat) := by
  have top := input.inRange.2
  have fits (k : Nat) (hk : k ≤ n) : intFits .I32 true (k : Int) = true := by
    simp [intFits, intMinMax]
    omega
  exact .rem input (.literal rfl) ⟨by decide, fits _ (Nat.div_le_self ..)⟩
    (fits _ (Nat.mod_le ..))

end LeanC.Clight
