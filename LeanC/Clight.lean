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

/-- Rocq spelling of the supported Clight operands. Used to check the shared
allocation declarations when the Lean module is compiled. -/
def I32.toClight {Γ} [CContext Γ] : I32 Γ → String
  | .temp ref => s!"(Etempvar {ref.toNat + 1}%positive tint)"
  | .literal value _ => s!"(Econst_int (Int.repr ({value})%Z) tint)"
  | .rem left right => s!"(Ebinop Omod {left.toClight} {right.toClight} tint)"

/-- Construction establishes the signed result for every input in the declared
environment family. A path precondition can be expressed in the input type. -/
structure CheckedI32 {Γ : Type u} [CContext Γ] {Input : Type v}
    (bindings : Input → I32Bindings Γ) (value : Input → Int) where
  term : I32 Γ
  evaluates : ∀ x, I32EvaluatesIn (bindings x) term.toExpr (value x)

namespace CheckedI32
variable {Γ : Type u} [CContext Γ] {Input : Type v} {env : Input → I32Bindings Γ}

def temp (ref : CVarRef Γ CInt32Type) {value : Input → Int}
    (initialized : ∀ x, (env x).lookup ref.toNat = some (value x)) : CheckedI32 env value :=
  ⟨.temp ref, fun x => .var ref (initialized x)⟩

def literal (z : Int) (fits : intFits .I32 true z = true) :
    CheckedI32 env (fun _ => z) := ⟨.literal z fits, fun _ => .literal fits⟩

private theorem remainder_fits (x y : Int) (nonzero : y ≠ 0)
    (range : -2147483648 ≤ y ∧ y ≤ 2147483647) : intFits .I32 true (x.tmod y) = true := by
  simp only [intFits, intMinMax, decide_eq_true_eq]
  by_cases positive : 0 < y
  · have upper := Int.tmod_lt_of_pos x positive
    have lower := Int.lt_tmod_of_pos x positive
    omega
  · have positive' : 0 < -y := by omega
    have upper := Int.tmod_lt_of_pos x positive'
    have lower := Int.lt_tmod_of_pos x positive'
    rw [Int.tmod_neg] at upper lower
    omega

def rem {f g} (l : CheckedI32 env f) (r : CheckedI32 env g)
    (defined : ∀ x, I32DivisionDefined (f x) (g x)) :
    CheckedI32 env (fun x => (f x).tmod (g x)) :=
  ⟨.rem l.term r.term, fun x => .rem (l.evaluates x) (r.evaluates x) (defined x)
    (remainder_fits _ _ (defined x).1 (r.evaluates x).inRange)⟩

end CheckedI32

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
