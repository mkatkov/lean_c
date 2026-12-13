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
  | scalar {kind : IntKind} (a : ScalarTerm Γ [] (.integer (.fixed kind))) : Control a.expr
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
  | scalar {kind : IntKind} {a : ScalarTerm Γ [] (.integer (.fixed kind))} {x}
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

private theorem scalar_range {k : IntKind} {t : ScalarTerm Γ [] (.integer (.fixed k))} {x : Int}
    (run : t.Evaluates .x86_64 b (.integerResult x)) : InRange k x := by
  cases run with
  | parameter j => exact Fin.elim0 j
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

namespace LeanC.Native.Control
open LeanC.Clight LeanC.Clight.IntegerModel
variable {Γ : Type u} [CContext Γ] {b : IntegerBindings}
    {sz : CIntSize} {sg : Bool} {a : CExpr Γ (CIntType sz sg)}
    {x y : Int} {n m : Nat}

private theorem extend {a : CExpr Γ CInt32Type} {src dst : I32Bindings Γ}
    (run : I32EvaluatesIn src a x)
    (incl : ∀ i z, src.lookup i = some z → dst.lookup i = some z) :
    I32EvaluatesIn dst a x := by
  induction run with
  | var ref h => exact .var ref (incl _ _ h)
  | literal h => exact .literal h
  | neg _ h arg => exact .neg arg h
  | add _ _ h l r => exact .add l r h
  | sub _ _ h l r => exact .sub l r h
  | mul _ _ h l r => exact .mul l r h
  | div _ _ h l r => exact .div l r h
  | rem _ _ h fit l r => exact .rem l r h fit

/-- Two I32 leaves may use different subsets of the inputs. They agree
on every common slot because both embed into the same environment. -/
private theorem same_leaf {a : CExpr Γ CInt32Type} {s t : I32Bindings Γ}
    (left : I32EvaluatesIn s a x) (right : I32EvaluatesIn t a y)
    (ls : ∀ i z, s.lookup i = some z → b i = some (.s32,z))
    (rt : ∀ i z, t.lookup i = some z → b i = some (.s32,z)) : x = y := by
  let both : I32Bindings Γ := {
    lookup := fun i => (s.lookup i).or (t.lookup i)
    valid := by
      intro i z h
      cases h₁ : s.lookup i with
      | none => rw [h₁] at h; exact t.valid i z h
      | some w =>
        rw [h₁] at h
        cases h
        exact s.valid _ _ h₁ }
  apply I32EvaluatesIn.unique (env := both) (extend left ?_) (extend right ?_)
  · intro i z h
    change (s.lookup i).or _ = _
    rw [h]
    rfl
  · intro i z h
    change (s.lookup i).or _ = _
    cases hs : s.lookup i with
    | none => exact h
    | some w =>
      have same := (Prod.mk.inj (Option.some.inj ((ls i w hs).symm.trans (rt i z h)))).2
      rw [same]
      rfl

/-- Recover exactly the active premises. This also characterizes the
absence of a value when a selected operand is undefined. -/
theorem eval_iff (p : Control a) (b : IntegerBindings) (x : Int) (n : Nat) :
    EvalIn b p x n ↔ match sz, sg, a, p with
    | _, _, _, @Control.leaf _ _ e _ =>
      n = 0 ∧ ∃ src : I32Bindings Γ, I32EvaluatesIn src e x ∧
        ∀ i y, src.lookup i = some y → b i = some (.s32,y)
    | _, _, _, @Control.integer _ _ kind t => n = 0 ∧ t.Evaluates b x
    | _, _, _, @Control.scalar _ _ kind t => n = 0 ∧ t.Evaluates .x86_64 b (.integerResult x)
    | _, _, _, .cast dst arg => ∃ y, EvalIn b arg y n ∧ x = convertInt dst y
    | _, _, _, .tern c t f _ => ∃ y s k, EvalIn b c y s ∧
        (if y = 0 then EvalIn b f x k else EvalIn b t x k) ∧ n = s + (k + 1)
    | _, _, _, .land l r =>
      (∃ s, EvalIn b l 0 s ∧ x = 0 ∧ n = s + 1) ∨
      (∃ y z s k, EvalIn b l y s ∧ y ≠ 0 ∧ EvalIn b r z k ∧
        x = (if z ≠ 0 then 1 else 0) ∧ n = s + (k + 2))
    | _, _, _, .lor l r =>
      (∃ y s, EvalIn b l y s ∧ y ≠ 0 ∧ x = 1 ∧ n = s + 1) ∨
      (∃ z s k, EvalIn b l 0 s ∧ EvalIn b r z k ∧
        x = (if z ≠ 0 then 1 else 0) ∧ n = s + (k + 2)) := by
  constructor
  · intro h
    cases h with
    | i32 run incl => exact ⟨rfl,_,run,incl⟩
    | integer run | scalar run => exact ⟨rfl,run⟩
    | cast dst run => exact ⟨_,run,rfl⟩
    | yes g nz t => exact ⟨_,_,_,g,by simpa only [ite_eq_right nz] using t,rfl⟩
    | no g f => exact ⟨_,_,_,g,f,rfl⟩
    | andSkip l => exact .inl ⟨_,l,rfl,rfl⟩
    | andRight l nz r => exact .inr ⟨_,_,_,_,l,nz,r,rfl,rfl⟩
    | orSkip l nz => exact .inl ⟨_,_,l,nz,rfl,rfl⟩
    | orRight l r => exact .inr ⟨_,_,_,l,r,rfl,rfl⟩
  · cases p with
    | leaf => rintro ⟨rfl,_,run,incl⟩; exact .i32 run incl
    | integer => rintro ⟨rfl,h⟩; exact .integer h
    | scalar => rintro ⟨rfl,h⟩; exact .scalar h
    | cast => rintro ⟨_,h,rfl⟩; exact .cast _ h
    | tern =>
      rintro ⟨y,_,_,g,arm,rfl⟩
      by_cases h : y = 0
      · subst y; exact .no g arm
      · rw [ite_eq_right h] at arm; exact .yes g h arm
    | land =>
      rintro (⟨_,l,rfl,rfl⟩ | ⟨_,_,_,_,l,nz,r,rfl,rfl⟩)
      · exact .andSkip l
      · exact .andRight l nz r
    | lor =>
      rintro (⟨_,_,l,nz,rfl,rfl⟩ | ⟨_,_,_,l,r,rfl,rfl⟩)
      · exact .orSkip l nz
      · exact .orRight l r

/-- Source determinism fixes both the value and the number of tests.
In particular, the resource proof cannot follow a different guard. -/
theorem EvalIn.unique {p : Control a} (h : EvalIn b p x n) (other : EvalIn b p y m) :
    x = y ∧ n = m := by
  induction h generalizing y m with
  | i32 run incl =>
    obtain ⟨rfl,_,run',incl'⟩ := (eval_iff _ _ _ _).mp other
    exact ⟨same_leaf run run' incl incl',rfl⟩
  | integer run =>
    obtain ⟨rfl,run'⟩ := (eval_iff _ _ _ _).mp other
    exact ⟨Option.some.inj (run.correct.symm.trans run'.correct),rfl⟩
  | scalar run =>
    obtain ⟨rfl,run'⟩ := (eval_iff _ _ _ _).mp other
    have eq := Option.some.inj (run.correct.symm.trans run'.correct)
    cases eq
    exact ⟨rfl,rfl⟩
  | cast dst _ ih =>
    obtain ⟨_,arg,rfl⟩ := (eval_iff _ _ _ _).mp other
    obtain ⟨rfl,rfl⟩ := ih arg
    exact ⟨rfl,rfl⟩
  | yes _ nz _ guard arm =>
    obtain ⟨_,_,_,g,r,rfl⟩ := (eval_iff _ _ _ _).mp other
    obtain ⟨rfl,rfl⟩ := guard g
    rw [ite_eq_right nz] at r
    obtain ⟨rfl,rfl⟩ := arm r
    exact ⟨rfl,rfl⟩
  | no _ _ guard arm =>
    obtain ⟨_,_,_,g,r,rfl⟩ := (eval_iff _ _ _ _).mp other
    obtain ⟨rfl,rfl⟩ := guard g
    obtain ⟨rfl,rfl⟩ := arm r
    exact ⟨rfl,rfl⟩
  | andSkip _ guard =>
    rcases (eval_iff _ _ _ _).mp other with ⟨_,g,rfl,rfl⟩ | ⟨_,_,_,_,g,nz,_⟩
    · rw [(guard g).2]; exact ⟨rfl,rfl⟩
    · exact (nz (guard g).1.symm).elim
  | andRight _ nz _ guard arm =>
    rcases (eval_iff _ _ _ _).mp other with ⟨_,g,_⟩ | ⟨_,_,_,_,g,_,r,rfl,rfl⟩
    · exact (nz (guard g).1).elim
    · obtain ⟨rfl,rfl⟩ := arm r
      rw [(guard g).2]; exact ⟨rfl,rfl⟩
  | orSkip _ nz guard =>
    rcases (eval_iff _ _ _ _).mp other with ⟨_,_,g,_,rfl,rfl⟩ | ⟨_,_,_,g,_⟩
    · rw [(guard g).2]; exact ⟨rfl,rfl⟩
    · exact (nz (guard g).1).elim
  | orRight _ _ guard arm =>
    rcases (eval_iff _ _ _ _).mp other with ⟨_,_,g,nz,_⟩ | ⟨_,_,_,g,r,rfl,rfl⟩
    · exact (nz (guard g).1.symm).elim
    · obtain ⟨rfl,rfl⟩ := arm r
      rw [(guard g).2]; exact ⟨rfl,rfl⟩

end LeanC.Native.Control
