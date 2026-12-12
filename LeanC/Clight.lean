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

/-- Recover the arithmetic tree from typed operator cases. A source
evaluation derivation certifies the operator instances. -/
private def readTree {Γ} [CContext Γ] {α} [IsCType α] : CExpr Γ α → Option Model.Tree
  | .var ref => some (.slot ref.toNat)
  | .lit (.intLit .I32 true z _) _ => some (.literal z)
  | @CExpr.unop _ _ _ In _ _ _ _ _ op a =>
    if unaryOperation op = .neg then Model.Tree.neg <$> readTree (α := In) a else none
  | @CExpr.binop _ _ _ In _ _ _ _ _ op l r => do
    let operation : Model.Op ← match binaryOperation op with
      | .add => some .plusOp | .sub => some .minusOp | .mul => some .timesOp
      | .div => some .quotOp | .mod => some .remOp | _ => none
    return .binary operation (← readTree (α := In) l) (← readTree (α := In) r)
  | _ => none

private theorem I32.read_toExpr {Γ} [CContext Γ] (t : I32 Γ) :
    readTree t.toExpr = some t.tree := by
  induction t <;> simp_all [toExpr, readTree, tree, unaryOperation, binaryOperation,
    IsCUnOp.operation, IsCBinOp.operation]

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
    simp only [I32.toExpr, evalI32In?, unaryOperation, IsCUnOp.operation]
    cases evalI32In? env a.toExpr with
    | none => rfl
    | some x => exact Model.checked_eq (-x)
  | add l r hl hr | sub l r hl hr | mul l r hl hr | div l r hl hr | rem l r hl hr =>
    change Model.bind2 _ (Model.meaning env.lookup l.tree) (Model.meaning env.lookup r.tree) = _
    rw [hl, hr]
    simp only [I32.toExpr, evalI32In?, binaryOperation, IsCBinOp.operation]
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

private theorem checked_result {x z : Int} :
    checkedI32 x = some z ↔ x = z ∧ intFits .I32 true x = true := by
  unfold checkedI32
  split <;> simp_all

private theorem I32.evaluates_of_eval {Γ} [CContext Γ] (t : I32 Γ) (env : I32Bindings Γ) {z : Int}
    (h : evalI32In? env t.toExpr = some z) : I32EvaluatesIn env t.toExpr z := by
  induction t generalizing z with
  | temp ref => exact .var ref h
  | literal v fits =>
    have eq := (checked_result.mp h).1
    subst z
    exact .literal fits
  | neg a ih =>
    change (evalI32In? env a.toExpr).bind (fun x => checkedI32 (-x)) = some z at h
    obtain ⟨x, hx, hv⟩ := Option.bind_eq_some_iff.mp h
    obtain ⟨rfl, fits⟩ := checked_result.mp hv
    exact .neg (ih hx) fits
  | add l r hl hr | sub l r hl hr | mul l r hl hr | div l r hl hr | rem l r hl hr =>
    simp only [toExpr, evalI32In?, binaryOperation, IsCBinOp.operation, Bind.bind, Option.bind_eq_some_iff] at h
    obtain ⟨x, hx, y, hy, hv⟩ := h
    first
    | obtain ⟨rfl, fits⟩ := checked_result.mp hv
      first | exact .add (hl hx) (hr hy) fits | exact .sub (hl hx) (hr hy) fits | exact .mul (hl hx) (hr hy) fits
    | change (if y = 0 then none else checkedI32 (x.tdiv y)) = some z at hv
      split at hv
      · contradiction
      · rename_i nz
        obtain ⟨rfl, fits⟩ := checked_result.mp hv
        exact .div (hl hx) (hr hy) ⟨nz, fits⟩
    | change (if y = 0 then none else (checkedI32 (x.tdiv y)).bind (fun _ => checkedI32 (x.tmod y))) = some z at hv
      split at hv
      · contradiction
      · rename_i nz
        obtain ⟨_, hq, hm⟩ := Option.bind_eq_some_iff.mp hv
        obtain ⟨rfl, fits⟩ := checked_result.mp hm
        exact .rem (hl hx) (hr hy) ⟨nz, (checked_result.mp hq).2⟩ fits

/-- Universal source half of the Clight refinement. The same word denotes the
specified value on every input on which this CExpr has a defined derivation. -/
theorem I32.word_correct {Γ} [CContext Γ] (t : I32 Γ) {env : I32Bindings Γ} {z}
    (h : I32EvaluatesIn env t.toExpr z) :
    Model.wordValue env.lookup t.tree.word = some z := by
  rw [Model.wordValue, Model.decode_word]
  exact (t.meaning_agrees env).trans h.agrees

/-- Membership in the signed-I32 syntax depends on the original expression alone. -/
def I32.Admitted {Γ} [CContext Γ] (e : CExpr Γ CInt32Type) : Prop :=
  ∃ t : I32 Γ, t.toExpr = e

/-- Reify the original expression once. Membership ensures that every node
uses the built-in signed operators, including on inputs where they are undefined. -/
def I32.reify {Γ} [CContext Γ] (e : CExpr Γ CInt32Type) (h : Admitted e) : Model.Tree :=
  (readTree e).get (by obtain ⟨t, rfl⟩ := h; simp [t.read_toExpr])

theorem I32.reify_exact {Γ} [CContext Γ] (t : I32 Γ) (h : Admitted t.toExpr) :
    reify t.toExpr h = t.tree := by
  simp [reify, t.read_toExpr]

theorem I32.reify_iff {Γ} [CContext Γ] (e : CExpr Γ CInt32Type) (h : Admitted e)
    (env : I32Bindings Γ) (z : Int) :
    Model.meaning env.lookup (reify e h) = some z ↔ I32EvaluatesIn env e z := by
  obtain ⟨t, rfl⟩ := h
  rw [reify_exact t ⟨t, rfl⟩, t.meaning_agrees]
  exact ⟨t.evaluates_of_eval env, I32EvaluatesIn.agrees⟩

/-- On the built-in syntax, decoding and evaluation recover exactly the native
source derivations, including their definedness domain. -/
theorem I32.word_iff {Γ} [CContext Γ] (t : I32 Γ) (env : I32Bindings Γ) (z : Int) :
    Model.wordValue env.lookup t.tree.word = some z ↔ I32EvaluatesIn env t.toExpr z := by
  constructor
  · intro h
    rw [Model.wordValue, Model.decode_word] at h
    exact t.evaluates_of_eval env ((t.meaning_agrees env).symm.trans h)
  · exact t.word_correct

/-- Encode once, before any inputs are available. The data comes from the
original public expression. Its certificate covers every environment and value. -/
def I32.encode {Γ} [CContext Γ] (e : CExpr Γ CInt32Type) (h : Admitted e) :
    { w : String // ∀ env z, Model.wordValue env.lookup w = some z ↔ I32EvaluatesIn env e z } := by
  refine ⟨(reify e h).word, fun env z => ?_⟩
  rw [Model.wordValue, Model.decode_word]
  exact reify_iff e h env z

theorem I32.encode_exact {Γ} [CContext Γ] {e : CExpr Γ CInt32Type} (h : Admitted e) :
    ∃ t : I32 Γ, t.toExpr = e ∧ (encode e h).val = t.tree.word ∧
      Model.decode (encode e h).val = some t.tree := by
  obtain ⟨t, rfl⟩ := h
  have word : (encode t.toExpr ⟨t, rfl⟩).val = t.tree.word := by
    exact congrArg Model.Tree.word (reify_exact t _)
  exact ⟨t, rfl, word, word.symm ▸ Model.decode_word _⟩

/-- Compatibility entry point for callers with a defined source run. -/
def certifiedI32Word {Γ} [CContext Γ] {e : CExpr Γ CInt32Type} {env₀ z₀}
    (member : I32EvaluatesIn env₀ e z₀) :
    { w : String // ∀ env z, I32EvaluatesIn env e z → Model.wordValue env.lookup w = some z } :=
  let checked := I32.encode e (I32.covers member)
  ⟨checked.val, fun env z => (checked.property env z).mpr⟩

theorem i32Word_correct {Γ} [CContext Γ] {e : CExpr Γ CInt32Type} {env₀ z₀}
    (member : I32EvaluatesIn env₀ e z₀) :
    ∃ t : I32 Γ, t.toExpr = e ∧ (certifiedI32Word member).val = t.tree.word ∧
      Model.decode (certifiedI32Word member).val = some t.tree :=
  I32.encode_exact (I32.covers member)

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
  apply decide_eq_true
  change -2147483648 ≤ x.tmod y ∧ x.tmod y ≤ 2147483647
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
