import LeanC.Clight.Model

namespace LeanC.Clight

/-- The arithmetic fragment lowered to CompCert temporaries and signed-int operators.
Slot zero maps to positive identifier one. -/
inductive I32 (Γ : Type u) [CContext Γ] where
  | temp (ref : CVarRef Γ CInt32Type)
  | literal (value : Int) (fits : intFits .I32 true value = true)
  | neg (operand : I32 Γ)
  | add (left right : I32 Γ)
  | sub (left right : I32 Γ)
  | mul (left right : I32 Γ)
  | div (left right : I32 Γ)
  | rem (left right : I32 Γ)

def I32.toExpr {Γ} [CContext Γ] : I32 Γ → CExpr Γ CInt32Type
  | .temp ref => .var ref
  | .literal value fits => .lit (.intLit .I32 true value rfl) fits
  | .neg t => .unop CNegOp.neg t.toExpr
  | .add left right => .binop CAddOp.add left.toExpr right.toExpr
  | .sub left right => .binop CSubOp.sub left.toExpr right.toExpr
  | .mul left right => .binop CMulOp.mul left.toExpr right.toExpr
  | .div left right => .binop CDivOp.div left.toExpr right.toExpr
  | .rem left right => .binop CModOp.mod left.toExpr right.toExpr


/-- Human-readable Rocq spelling. Certified lowering uses the shared word and CompCert AST. -/
def I32.toClight {Γ} [CContext Γ] : I32 Γ → String
  | .temp ref => s!"(Etempvar {ref.toNat + 1}%positive tint)"
  | .literal value _ => s!"(Econst_int (Int.repr ({value})%Z) tint)"
  | .neg t => s!"(Eunop Oneg {t.toClight} tint)"
  | .add left right => s!"(Ebinop Oadd {left.toClight} {right.toClight} tint)"
  | .sub left right => s!"(Ebinop Osub {left.toClight} {right.toClight} tint)"
  | .mul left right => s!"(Ebinop Omul {left.toClight} {right.toClight} tint)"
  | .div left right => s!"(Ebinop Odiv {left.toClight} {right.toClight} tint)"
  | .rem left right => s!"(Ebinop Omod {left.toClight} {right.toClight} tint)"


def I32.tree {Γ} [CContext Γ] : I32 Γ → Model.Tree
  | .temp ref => .slot ref.toNat
  | .literal z _ => .literal z
  | .neg a => .neg a.tree
  | .add l r => .binary .plusOp l.tree r.tree
  | .sub l r => .binary .minusOp l.tree r.tree
  | .mul l r => .binary .timesOp l.tree r.tree
  | .div l r => .binary .quotOp l.tree r.tree
  | .rem l r => .binary .remOp l.tree r.tree

/-- Recover the arithmetic tree from legacy syntax. Spelling identifies a
candidate. A source evaluation derivation certifies the operator instances. -/
private def readTree {Γ} [CContext Γ] {α} [IsCType α] : CExpr Γ α → Option Model.Tree
  | .var ref => some (.slot ref.toNat)
  | .lit (.intLit .I32 true z _) _ => some (.literal z)
  | @CExpr.unop _ _ _ In _ _ _ _ _ op a =>
    if emitUnOp op = "-" then Model.Tree.neg <$> readTree (α := In) a else none
  | @CExpr.binop _ _ _ In _ _ _ _ _ op l r => do
    let operation : Model.Op ← match emitBinOp op with
      | "+" => some .plusOp | "-" => some .minusOp | "*" => some .timesOp
      | "/" => some .quotOp | "%" => some .remOp | _ => none
    return .binary operation (← readTree (α := In) l) (← readTree (α := In) r)
  | _ => none

private theorem I32.read_toExpr {Γ} [CContext Γ] (t : I32 Γ) :
    readTree t.toExpr = some t.tree := by
  induction t <;> simp_all [toExpr, readTree, tree, emitUnOp, emitBinOp,
    IsCUnOp.emitUn, IsCBinOp.emitBin]

/-- Input-independent encoding of an existing expression. Its preservation
theorem below requires the built-in signed-I32 evaluation judgment. -/
private def i32Word? {Γ} [CContext Γ] (e : CExpr Γ CInt32Type) : Option String :=
  Model.Tree.word <$> readTree e

/-- Every existing derivation on a CExpr has an exact representative in the
scoped syntax, even if the client built the CExpr directly. -/
theorem I32.covers {Γ} [CContext Γ] {env : I32Bindings Γ} {e z}
    (h : I32EvaluatesIn env e z) : ∃ t : I32 Γ, t.toExpr = e := by
  induction h with
  | var ref _ => exact ⟨.temp ref, rfl⟩
  | literal fits => exact ⟨.literal _ fits, rfl⟩
  | neg _ _ ih => obtain ⟨a, rfl⟩ := ih; exact ⟨.neg a, rfl⟩
  | add _ _ _ hl hr => obtain ⟨l, rfl⟩ := hl; obtain ⟨r, rfl⟩ := hr; exact ⟨.add l r, rfl⟩
  | sub _ _ _ hl hr => obtain ⟨l, rfl⟩ := hl; obtain ⟨r, rfl⟩ := hr; exact ⟨.sub l r, rfl⟩
  | mul _ _ _ hl hr => obtain ⟨l, rfl⟩ := hl; obtain ⟨r, rfl⟩ := hr; exact ⟨.mul l r, rfl⟩
  | div _ _ _ hl hr => obtain ⟨l, rfl⟩ := hl; obtain ⟨r, rfl⟩ := hr; exact ⟨.div l r, rfl⟩
  | rem _ _ _ _ hl hr => obtain ⟨l, rfl⟩ := hl; obtain ⟨r, rfl⟩ := hr; exact ⟨.rem l r, rfl⟩

private theorem I32.meaning_agrees {Γ} [CContext Γ] (env : I32Bindings Γ) (t : I32 Γ) :
    Model.meaning env.lookup t.tree = evalI32In? env t.toExpr := by
  induction t with
  | temp ref =>
    change Model.bind1 Model.checked (env.lookup ref.toNat) = env.lookup ref.toNat
    cases h : env.lookup ref.toNat with
    | none => rfl
    | some z => simp [Model.bind1, Model.checked_eq, checkedI32, (env.valid _ _ h).2]
  | literal z _ => exact Model.checked_eq z
  | neg a ih =>
    change Model.bind1 Model.checkedNeg (Model.meaning env.lookup a.tree) = _
    rw [ih]
    simp only [I32.toExpr, evalI32In?, emitUnOp, IsCUnOp.emitUn]
    cases evalI32In? env a.toExpr with
    | none => rfl
    | some x => exact Model.checked_eq (-x)
  | add l r hl hr | sub l r hl hr | mul l r hl hr | div l r hl hr | rem l r hl hr =>
    change Model.bind2 _ (Model.meaning env.lookup l.tree) (Model.meaning env.lookup r.tree) = _
    rw [hl, hr]
    simp only [I32.toExpr, evalI32In?, emitBinOp, IsCBinOp.emitBin]
    cases evalI32In? env l.toExpr with
    | none => rfl
    | some x =>
      cases evalI32In? env r.toExpr with
      | none => rfl
      | some y =>
        first
        | exact Model.checked_eq _
        | exact Model.division_eq x y _
        | change Model.division x y (x.tdiv y) = (if y = 0 then none else checkedI32 (x.tdiv y))
          rw [Model.division_eq]
          cases checkedI32 (x.tdiv y) <;> rfl

/-- Universal source half of the Clight refinement. The same word denotes the
specified value on every input on which this CExpr has a defined derivation. -/
theorem I32.word_correct {Γ} [CContext Γ] (t : I32 Γ) {env : I32Bindings Γ} {z}
    (h : I32EvaluatesIn env t.toExpr z) :
    Model.wordValue env.lookup t.tree.word = some z := by
  rw [Model.wordValue, Model.decode_word]
  exact (t.meaning_agrees env).trans h.agrees

/-- The word is computed from the original CExpr alone. One derivation
establishes membership; the conclusion applies to all its defined inputs. -/
private theorem reification_correct {Γ} [CContext Γ] {e : CExpr Γ CInt32Type} {env₀ z₀}
    (member : I32EvaluatesIn env₀ e z₀) :
    ∃ t : I32 Γ, t.toExpr = e ∧ i32Word? e = some t.tree.word ∧
      Model.decode t.tree.word = some t.tree ∧
      ∀ env z, I32EvaluatesIn env e z →
        Model.wordValue env.lookup t.tree.word = some z := by
  obtain ⟨t, rfl⟩ := I32.covers member
  exact ⟨t, rfl, by simp [i32Word?, t.read_toExpr], Model.decode_word _,
    fun _ _ => t.word_correct⟩

/-- Executable construction from a raw CExpr with an existing evaluation
derivation. Its data projection is independent of the input used as evidence. -/
def certifiedI32Word {Γ} [CContext Γ] {e : CExpr Γ CInt32Type} {env₀ z₀}
    (member : I32EvaluatesIn env₀ e z₀) :
    { w : String // ∀ env z, I32EvaluatesIn env e z → Model.wordValue env.lookup w = some z } := by
  have existsWord := reification_correct member
  have present : (i32Word? e).isSome := by
    obtain ⟨_, _, encoded, _⟩ := existsWord
    simp [encoded]
  refine ⟨(i32Word? e).get present, ?_⟩
  obtain ⟨_, _, encoded, _, sound⟩ := existsWord
  simpa only [encoded, Option.get_some] using sound

/-- The data projection of the public constructor encodes the exact original
tree. Its proof projection covers every defined input. -/
theorem i32Word_correct {Γ} [CContext Γ] {e : CExpr Γ CInt32Type} {env₀ z₀}
    (member : I32EvaluatesIn env₀ e z₀) :
    ∃ t : I32 Γ, t.toExpr = e ∧ (certifiedI32Word member).val = t.tree.word ∧
      Model.decode (certifiedI32Word member).val = some t.tree := by
  obtain ⟨t, same, encoded, decoded, _⟩ := reification_correct member
  have exactWord : (certifiedI32Word member).val = t.tree.word := by
    simp [certifiedI32Word, encoded]
  exact ⟨t, same, exactWord, exactWord.symm ▸ decoded⟩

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

def neg {f} (a : CheckedI32 env f) (fits : ∀ x, intFits .I32 true (-(f x)) = true) :
    CheckedI32 env (fun x => -(f x)) :=
  ⟨.neg a.term, fun x => .neg (a.evaluates x) (fits x)⟩

def add {f g} (l : CheckedI32 env f) (r : CheckedI32 env g)
    (fits : ∀ x, intFits .I32 true (f x + g x) = true) : CheckedI32 env (fun x => f x + g x) :=
  ⟨.add l.term r.term, fun x => .add (l.evaluates x) (r.evaluates x) (fits x)⟩

def sub {f g} (l : CheckedI32 env f) (r : CheckedI32 env g)
    (fits : ∀ x, intFits .I32 true (f x - g x) = true) : CheckedI32 env (fun x => f x - g x) :=
  ⟨.sub l.term r.term, fun x => .sub (l.evaluates x) (r.evaluates x) (fits x)⟩

def mul {f g} (l : CheckedI32 env f) (r : CheckedI32 env g)
    (fits : ∀ x, intFits .I32 true (f x * g x) = true) : CheckedI32 env (fun x => f x * g x) :=
  ⟨.mul l.term r.term, fun x => .mul (l.evaluates x) (r.evaluates x) (fits x)⟩

def div {f g} (l : CheckedI32 env f) (r : CheckedI32 env g)
    (defined : ∀ x, I32DivisionDefined (f x) (g x)) :
    CheckedI32 env (fun x => (f x).tdiv (g x)) :=
  ⟨.div l.term r.term, fun x => .div (l.evaluates x) (r.evaluates x) (defined x)⟩

theorem word_correct {f} (a : CheckedI32 env f) (x) :
    Model.wordValue (env x).lookup a.term.tree.word = some (f x) :=
  a.term.word_correct (a.evaluates x)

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
