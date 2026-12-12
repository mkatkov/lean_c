import LeanC.Clight
import LeanC.Clight.ScalarExpr

/-!
The control language and its source evaluation rules use LeanC alone.
Keep the original namespace so existing control terms and proofs apply.
-/
namespace LeanC.Native
open LeanC.Clight LeanC.Clight.IntegerModel
variable {Γ : Type u} [CContext Γ]

/-- Structural evidence for the original expression. Both branches must have
a lowering, even when one is undefined on the current input. -/
inductive Control : {sz : CIntSize} → {sg : Bool} → CExpr Γ (CIntType sz sg) → Type (u+1) where
  | leaf {a : CExpr Γ CInt32Type} (member : I32.Admitted a) : Control a
  | integer {kind : IntKind} (a : IntegerTerm Γ (.fixed kind)) : Control a.expr
  | scalar {kind : IntKind} (a : ScalarTerm Γ (.integer (.fixed kind))) : Control a.expr
  | cast (dst : IntKind) {sz sg} {a : CExpr Γ (CIntType sz sg)} (p : Control a) :
      Control (.cast a (.integer dst.size dst.signed))
  | tern {gs gb sz sg} {g : CExpr Γ (CIntType gs gb)} {l r : CExpr Γ (CIntType sz sg)}
      (guard : Control g) (yes : Control l) (no : Control r)
      (wide : promoteInt (.ofCType sz sg) = .ofCType sz sg) : Control (.tern g l r)
  | land {sz sg} {l r : CExpr Γ (CIntType sz sg)} (left : Control l) (right : Control r) :
      Control (.binop CLandOp.land l r)
  | lor {sz sg} {l r : CExpr Γ (CIntType sz sg)} (left : Control l) (right : Control r) :
      Control (.binop CLorOp.lor l r)

namespace Control
def ofI32 (a : I32 Γ) : Control a.toExpr := .leaf ⟨a, rfl⟩

theorem ofCType_size (k : IntKind) : IntKind.ofCType k.size k.signed = k := by
  cases k <;> rfl

/-- Insert C's usual arithmetic conversions *inside* the selected arm.
In particular, two byte operands have a signed-int result. -/
def select {gs gb ls lb rs rb} {g : CExpr Γ (CIntType gs gb)}
    {l : CExpr Γ (CIntType ls lb)} {r : CExpr Γ (CIntType rs rb)}
    (guard : Control g) (yes : Control l) (no : Control r) :
    let dst := commonInt (.ofCType ls lb) (.ofCType rs rb)
    Control (.tern g (.cast l (.integer dst.size dst.signed))
      (.cast r (.integer dst.size dst.signed))) := by
  let dst := commonInt (.ofCType ls lb) (.ofCType rs rb)
  refine .tern guard (.cast dst yes) (.cast dst no) ?_
  rw [ofCType_size]
  cases IntKind.ofCType ls lb <;> cases IntKind.ofCType rs rb <;> rfl

/-- The last index counts the conditional tests, including conversion of a
selected logical operand to zero or one. There is no premise on a skipped
operand's value, initialization, or arithmetic domain. -/
inductive EvalIn (b : IntegerBindings) :
    {sz : CIntSize} → {sg : Bool} → {a : CExpr Γ (CIntType sz sg)} → Control a → Int → Nat → Prop where
  | i32 {a : CExpr Γ CInt32Type} {h x} {src : I32Bindings Γ} (run : I32EvaluatesIn src a x)
      (included : ∀ i y, src.lookup i = some y → b i = some (.s32, y)) :
      EvalIn b (.leaf h : Control a) x 0
  | integer {kind : IntKind} {a : IntegerTerm Γ (.fixed kind)} {x} (run : a.Evaluates b x) :
      EvalIn b (.integer a) x 0
  | scalar {kind : IntKind} {a : ScalarTerm Γ (.integer (.fixed kind))} {x}
      (run : a.Evaluates .x86_64 b (.integerResult x)) : EvalIn b (.scalar a) x 0
  | cast (dst : IntKind) {sz sg} {a : CExpr Γ (CIntType sz sg)} {p : Control a} {x n}
      (run : EvalIn b p x n) : EvalIn b (.cast dst p) (convertInt dst x) n
  | yes {gs gb sz sg} {g : CExpr Γ (CIntType gs gb)} {l r : CExpr Γ (CIntType sz sg)}
      {wide : promoteInt (.ofCType sz sg) = .ofCType sz sg} {c : Control g} {t : Control l} {f : Control r} {x y n m}
      (test : EvalIn b c x n) (nz : x ≠ 0) (chosen : EvalIn b t y m) :
      EvalIn b (.tern c t f wide) y (n + (m + 1))
  | no {gs gb sz sg} {g : CExpr Γ (CIntType gs gb)} {l r : CExpr Γ (CIntType sz sg)}
      {wide : promoteInt (.ofCType sz sg) = .ofCType sz sg} {c : Control g} {t : Control l} {f : Control r} {y n m}
      (test : EvalIn b c 0 n) (chosen : EvalIn b f y m) :
      EvalIn b (.tern c t f wide) y (n + (m + 1))
  | andSkip {sz sg} {l r : CExpr Γ (CIntType sz sg)} {p : Control l} {q : Control r} {n} (left : EvalIn b p 0 n) :
      EvalIn b (.land p q) 0 (n + 1)
  | andRight {sz sg} {l r : CExpr Γ (CIntType sz sg)} {p : Control l} {q : Control r} {x y n m}
      (left : EvalIn b p x n) (nz : x ≠ 0) (right : EvalIn b q y m) :
      EvalIn b (.land p q) (if y ≠ 0 then 1 else 0) (n + (m + 2))
  | orSkip {sz sg} {l r : CExpr Γ (CIntType sz sg)} {p : Control l} {q : Control r} {x n} (left : EvalIn b p x n) (nz : x ≠ 0) :
      EvalIn b (.lor p q) 1 (n + 1)
  | orRight {sz sg} {l r : CExpr Γ (CIntType sz sg)} {p : Control l} {q : Control r} {y n m}
      (left : EvalIn b p 0 n) (right : EvalIn b q y m) :
      EvalIn b (.lor p q) (if y ≠ 0 then 1 else 0) (n + (m + 2))

variable {b : IntegerBindings} {sz : CIntSize} {sg : Bool}
    {a : CExpr Γ (CIntType sz sg)} {p : Control a}

theorem signed_range {x : Int} (fit : -2147483648 ≤ x ∧ x ≤ 2147483647) : InRange .s32 x := by
  change -2147483648 ≤ x ∧ x < 2147483648
  omega

private theorem scalar_range {k : IntKind} {t : ScalarTerm Γ (.integer (.fixed k))} {x : Int}
    (run : t.Evaluates .x86_64 b (.integerResult x)) : InRange k x := by
  cases run with
  | integer h => exact h.range
  | floatNot | floatCompare => exact truthInt_range _
  | intCast => exact convert_range _ _
  | fromFloat _ _ ok =>
    obtain ⟨z,_,_,rfl⟩ := FloatModel.floatToInt_some.mp ok
    exact convert_range _ _

theorem EvalIn.range {x n} (h : EvalIn b p x n) : InRange (.ofCType sz sg) x := by
  induction h with
  | i32 run _ => exact signed_range run.inRange
  | integer run => rw [ofCType_size]; exact run.range
  | scalar run => rw [ofCType_size]; exact scalar_range run
  | cast => rw [ofCType_size]; exact convert_range _ _
  | yes _ _ _ _ it => exact it
  | no _ _ _ iff => exact iff
  | andSkip | orSkip => decide
  | andRight | orRight => split <;> decide

variable {Input : Type v} {bindings : Input → IntegerBindings} {value : Input → Int}

theorem EvalIn.checked {kind : IntKind} (t : CheckedInteger Γ bindings (.fixed kind) value)
    (i : Input) : EvalIn (bindings i) (.integer t.term) (value i) 0 :=
  .integer (t.evaluates i)

theorem EvalIn.checkedScalar {kind : IntKind}
    (t : CheckedScalarExpr Γ bindings (.integer (.fixed kind)) value .x86_64)
    (i : Input) : EvalIn (bindings i) (.scalar t.term) (value i) 0 :=
  .scalar (t.evaluates i)

section Selection
variable {gs ls rs : CIntSize} {gb lb rb : Bool} {g : CExpr Γ (CIntType gs gb)}
    {l : CExpr Γ (CIntType ls lb)} {r : CExpr Γ (CIntType rs rb)}
    {c : Control g} {t : Control l} {f : Control r} {x y : Int} {n m : Nat}

theorem EvalIn.selectYes (test : EvalIn b c x n) (nz : x ≠ 0) (chosen : EvalIn b t y m) :
    EvalIn b (select c t f) (convertInt (commonInt (.ofCType ls lb) (.ofCType rs rb)) y)
      (n + (m + 1)) :=
  .yes test nz (.cast _ chosen)

theorem EvalIn.selectNo (test : EvalIn b c 0 n) (chosen : EvalIn b f y m) :
    EvalIn b (select c t f) (convertInt (commonInt (.ofCType ls lb) (.ofCType rs rb)) y)
      (n + (m + 1)) :=
  .no test (.cast _ chosen)
end Selection

section Logical
variable {ls rs : CIntSize} {lb rb : Bool}
    {l : CExpr Γ (CIntType ls lb)} {r : CExpr Γ (CIntType rs rb)}
    {left : Control l} {right : Control r} {x y : Int} {n m : Nat}

/-- The source binary node requires equal operand types. Converting to U64
preserves truth for all eight integer types, including negative inputs. -/
def logicalAnd (p : Control l) (q : Control r) :=
  land (.cast .u64 p) (.cast .u64 q)

def logicalOr (p : Control l) (q : Control r) :=
  lor (.cast .u64 p) (.cast .u64 q)

private theorem widened_nonzero {kind : IntKind} (h : InRange kind x) :
    convertInt .u64 x ≠ 0 ↔ x ≠ 0 := by
  have bounds : -18446744073709551616 < x ∧ x < 18446744073709551616 := by
    cases kind <;> simp [InRange, lowerBound, span] at h <;> omega
  have eq : convertInt .u64 x = x % 18446744073709551616 := by
    change (x - 0).fmod 18446744073709551616 + 0 = _
    rw [Int.fmod_eq_emod_of_nonneg _ (by decide), Int.sub_zero, Int.add_zero]
  constructor
  · intro nz zero
    subst x
    exact nz rfl
  · intro nz zero
    rw [zero] at eq
    omega

theorem EvalIn.logicalAndSkip (a : EvalIn b left 0 n) :
    EvalIn b (logicalAnd left right) 0 (n+1) :=
  .andSkip (.cast .u64 a)

theorem EvalIn.logicalAndRight (a : EvalIn b left x n) (nz : x ≠ 0) (d : EvalIn b right y m) :
    EvalIn b (logicalAnd left right) (if y ≠ 0 then 1 else 0) (n+(m+2)) := by
  have run := EvalIn.andRight (.cast .u64 a) ((widened_nonzero a.range).mpr nz) (.cast .u64 d)
  simp only [widened_nonzero d.range] at run
  exact run

theorem EvalIn.logicalOrSkip (a : EvalIn b left x n) (nz : x ≠ 0) :
    EvalIn b (logicalOr left right) 1 (n+1) :=
  .orSkip (.cast .u64 a) ((widened_nonzero a.range).mpr nz)

theorem EvalIn.logicalOrRight (a : EvalIn b left 0 n) (d : EvalIn b right y m) :
    EvalIn b (logicalOr left right) (if y ≠ 0 then 1 else 0) (n+(m+2)) := by
  have run := EvalIn.orRight (.cast .u64 a) (.cast .u64 d)
  simp only [widened_nonzero d.range] at run
  exact run
end Logical

section Signed
variable {src : I32Bindings Γ} {exp : CExpr Γ CInt32Type}
def signedBindings (src : I32Bindings Γ) : IntegerBindings :=
  fun i => (src.lookup i).map (.s32, ·)

abbrev Eval (src : I32Bindings Γ) (term : Control exp) (x : Int) (n : Nat) :=
  EvalIn (signedBindings src) term x n

theorem EvalIn.leaf {x h} (run : I32EvaluatesIn src exp x) :
    Eval src (.leaf h : Control exp) x 0 :=
  .i32 run (fun i y found => by simp [signedBindings, found])

end Signed
end Control
end LeanC.Native
