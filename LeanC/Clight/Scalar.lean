import LeanC.Clight

/-! Checked Clight expressions for unsigned bytes and signed 32-bit integers.
The source judgment relates a scoped `CExpr`, its interchange tree and its
mathematical value. Constructors use it to certify a whole input family. -/

namespace LeanC.Clight
open Model (Kind Tree)
open Model.Kind
universe u v

abbrev ScalarType (k : Kind) :=
  CIntType (match k with | signedInt => .I32 | unsignedByte => .I8)
    (match k with | signedInt => true | unsignedByte => false)

private def intBinary {Γ : Type u} [CContext Γ] (op : Model.Op)
    (l r : CExpr Γ CInt32Type) : CExpr Γ CInt32Type :=
  match op with
  | .plusOp => .binop CAddOp.add l r | .minusOp => .binop CSubOp.sub l r
  | .timesOp => .binop CMulOp.mul l r | .quotOp => .binop CDivOp.div l r
  | .remOp => .binop CModOp.mod l r

private theorem byteLiteral_range (n : Fin 256) : 0 ≤ (n.val : Int) ∧ (n.val : Int) ≤ 255 :=
  ⟨Int.natCast_nonneg _, Int.ofNat_le.mpr (Nat.le_of_lt_succ n.isLt)⟩

private theorem byteSum_fits {x y : Int} (hx : 0 ≤ x ∧ x ≤ 255) (hy : 0 ≤ y ∧ y ≤ 255) :
    intFits .I32 true (x + y) = true :=
  decide_eq_true ⟨Int.le_trans (by decide : (-2147483648 : Int) ≤ 0) (Int.add_nonneg hx.1 hy.1),
    Int.le_trans (Int.add_le_add hx.2 hy.2) (by decide : (255 : Int) + 255 ≤ 2147483647)⟩

/-- Each rule names both the actual scoped CExpr and its concrete interchange
tree. Values are mathematical integers; narrowing uses Euclidean remainder. -/
inductive ScalarEval {Γ : Type u} [CContext Γ] :
    (Nat → Option Int) → (k : Kind) → CExpr Γ (ScalarType k) → Tree → Int → Prop where
  | signed (t : I32 Γ) (h : I32EvaluatesIn env t.toExpr z) :
      ScalarEval env.lookup signedInt t.toExpr t.tree z
  | intTemp (ref : CVarRef Γ CInt32Type) (initialized : lookup ref.toNat = some z)
      (fits : intFits .I32 true z = true) :
      ScalarEval lookup signedInt (.var ref) (.slot ref.toNat) z
  | intLit (z : Int) (fits : intFits .I32 true z = true) :
      ScalarEval lookup signedInt (.lit (.intLit .I32 true z rfl) fits) (.literal z) z
  | byteTemp (ref : CVarRef Γ CUInt8Type) (initialized : lookup ref.toNat = some z)
      (range : 0 ≤ z ∧ z ≤ 255) :
      ScalarEval lookup unsignedByte (.var ref) (.byteSlot ref.toNat) z
  | byteLit (n : Fin 256) :
      ScalarEval lookup unsignedByte
        (.lit (.intLit .I8 false n.val rfl) (decide_eq_true (byteLiteral_range n)))
        (.byteLiteral n.val) n.val
  | promote (operand : ScalarEval lookup unsignedByte e t z) :
      ScalarEval lookup signedInt (.cast e .promoteU8) (.promote t) z
  | narrow (operand : ScalarEval lookup signedInt e t z) :
      ScalarEval lookup unsignedByte (.cast e .narrowU8) (.narrow t) (z % 256)
  | byteAdd (left : ScalarEval lookup unsignedByte l a x) (right : ScalarEval lookup unsignedByte r b y) :
      ScalarEval lookup signedInt (.binop CAddOp.add l r) (.binary .plusOp a b) (x + y)
  | neg (operand : ScalarEval lookup signedInt e t z) (fits : intFits .I32 true (-z) = true) :
      ScalarEval lookup signedInt (.unop CNegOp.neg e) (.neg t) (-z)
  | binary (op : Model.Op) (left : ScalarEval lookup signedInt l a x)
      (right : ScalarEval lookup signedInt r b y) (defined : Model.applyOp op x y = some z) :
      ScalarEval lookup signedInt (intBinary op l r) (.binary op a b) z

theorem ScalarEval.byte_range {Γ} [CContext Γ] {e : CExpr Γ CUInt8Type}
    (h : ScalarEval lookup unsignedByte e t z) : 0 ≤ z ∧ z ≤ 255 := by
  cases h with
  | byteTemp _ _ range => exact range
  | byteLit n => exact byteLiteral_range n
  | narrow => exact ⟨Int.emod_nonneg _ (by decide), Int.le_of_lt_add_one (Int.emod_lt_of_pos _ (by decide))⟩

private theorem I32.resultKind {Γ} [CContext Γ] (t : I32 Γ) :
    Model.resultKind t.tree = signedInt := by cases t <;> rfl

theorem ScalarEval.correct {Γ} [CContext Γ] {e : CExpr Γ (ScalarType k)}
    (h : ScalarEval lookup k e t z) :
    Model.resultKind t = k ∧ Model.meaning lookup t = some z := by
  induction h with
  | signed t h =>
    exact ⟨t.resultKind, by simpa [Model.wordValue, Model.decode_word, Model.bind1] using t.word_correct h⟩
  | intTemp ref init fits =>
    exact ⟨rfl, by simp [Model.meaning, init, Model.bind1, Model.checked_eq, checkedI32, fits]⟩
  | intLit z fits => exact ⟨rfl, by simp [Model.meaning, Model.checked_eq, checkedI32, fits]⟩
  | byteTemp ref init range => exact ⟨rfl, by simp [Model.meaning, init, Model.bind1, Model.checkedByte_eq, range]⟩
  | byteLit n => exact ⟨rfl, by simp [Model.meaning, Model.checkedByte_eq, byteLiteral_range n]⟩
  | promote _ ih => exact ⟨rfl, ih.2⟩
  | narrow _ ih =>
    exact ⟨rfl, by simp [Model.meaning, ih.2, Model.bind1, Model.byteValue, Model.zmod,
      Int.fmod_eq_emod_of_nonneg _ (by decide : (0 : Int) ≤ 256)]⟩
  | byteAdd left right hl hr =>
    refine ⟨rfl, ?_⟩
    simp only [Model.meaning, hl.2, hr.2, Model.bind2]
    change Model.checked (_ + _) = _
    rw [Model.checked_eq]
    simp [checkedI32, byteSum_fits left.byte_range right.byte_range]
  | neg _ fits ih =>
    refine ⟨rfl, ?_⟩
    simp only [Model.meaning, ih.2, Model.bind1]
    change Model.checked (-_) = _
    simp [Model.checked_eq, checkedI32, fits]
  | binary op _ _ defined hl hr =>
    exact ⟨rfl, by simpa only [Model.meaning, hl.2, hr.2, Model.bind2] using defined⟩

/-- Construction records a domain-independent result type, including for an
empty input domain. The value and initialization obligations hold for each input. -/
structure CheckedScalar (Γ : Type u) [CContext Γ] {Input : Type v}
    (bindings : Input → Nat → Option Int) (k : Kind) (value : Input → Int) where
  expr : CExpr Γ (ScalarType k)
  tree : Tree
  type_correct : Model.resultKind tree = k
  evaluates : ∀ x, ScalarEval (bindings x) k expr tree (value x)

namespace CheckedScalar
variable {Γ : Type u} [CContext Γ] {Input : Type v} {env : Input → Nat → Option Int}

/-- Both kernels use this exact word, including the cast nodes and result kind. -/
theorem word_correct (a : CheckedScalar Γ env k f) :
    Model.decode a.tree.word = some a.tree ∧ Model.resultKind a.tree = k ∧
    ∀ x, Model.wordValue (env x) a.tree.word = some (f x) := by
  refine ⟨Model.decode_word _, a.type_correct, fun x => ?_⟩
  rw [Model.wordValue, Model.decode_word]
  exact (a.evaluates x).correct.2

def ofI32 {bindings : Input → I32Bindings Γ} (a : CheckedI32 bindings f) :
    CheckedScalar Γ (fun x => (bindings x).lookup) signedInt f :=
  ⟨a.term.toExpr, a.term.tree, a.term.resultKind, fun x => .signed _ (a.evaluates x)⟩

def intTemp (ref : CVarRef Γ CInt32Type) (init : ∀ x, env x ref.toNat = some (f x))
    (fits : ∀ x, intFits .I32 true (f x) = true) : CheckedScalar Γ env signedInt f :=
  ⟨.var ref, .slot _, rfl, fun x => .intTemp ref (init x) (fits x)⟩

def intLit (z : Int) (fits : intFits .I32 true z = true) :
    CheckedScalar Γ env signedInt (fun _ => z) :=
  ⟨_, _, rfl, fun _ => .intLit z fits⟩

def byteTemp (ref : CVarRef Γ CUInt8Type) (init : ∀ x, env x ref.toNat = some (f x))
    (range : ∀ x, 0 ≤ f x ∧ f x ≤ 255) : CheckedScalar Γ env unsignedByte f :=
  ⟨.var ref, .byteSlot _, rfl, fun x => .byteTemp ref (init x) (range x)⟩

/-- Check the original numeral before constructing the bounded literal. -/
def byteLit (n : Nat) (fits : n < 256 := by decide) :
    CheckedScalar Γ env unsignedByte (fun _ => (n : Int)) :=
  ⟨_, _, rfl, fun _ => .byteLit ⟨n, fits⟩⟩

def promote (a : CheckedScalar Γ env unsignedByte f) : CheckedScalar Γ env signedInt f :=
  ⟨.cast a.expr .promoteU8, .promote a.tree, rfl, fun x => .promote (a.evaluates x)⟩

def narrow (a : CheckedScalar Γ env signedInt f) :
    CheckedScalar Γ env unsignedByte (fun x => f x % 256) :=
  ⟨.cast a.expr .narrowU8, .narrow a.tree, rfl, fun x => .narrow (a.evaluates x)⟩

def neg (a : CheckedScalar Γ env signedInt f) (fits : ∀ x, intFits .I32 true (-(f x)) = true) :
    CheckedScalar Γ env signedInt (fun x => -(f x)) :=
  ⟨_, _, rfl, fun x => .neg (a.evaluates x) (fits x)⟩

def binary (op : Model.Op) (a : CheckedScalar Γ env signedInt f) (b : CheckedScalar Γ env signedInt g)
    (defined : ∀ x, Model.applyOp op (f x) (g x) = some (v x)) : CheckedScalar Γ env signedInt v :=
  ⟨_, _, rfl, fun x => .binary op (a.evaluates x) (b.evaluates x) (defined x)⟩

private def signedAdd (a : CheckedScalar Γ env signedInt f) (b : CheckedScalar Γ env signedInt g)
    (fits : ∀ x, intFits .I32 true (f x + g x) = true) :
    CheckedScalar Γ env signedInt (fun x => f x + g x) :=
  binary .plusOp a b (fun x => by
    change Model.checked _ = _
    simp [Model.checked_eq, checkedI32, fits])

def AddDomain (l r : Kind) (f g : Input → Int) : Prop :=
  match l, r with
  | unsignedByte, unsignedByte => True
  | _, _ => ∀ x, intFits .I32 true (f x + g x) = true

/-- Byte pairs always fit. A signed operand requires a proof about the
mathematical sum. Mixed operands receive the promotion on the byte side. -/
def add {l r} (a : CheckedScalar Γ env l f) (b : CheckedScalar Γ env r g)
    (safe : AddDomain l r f g := by trivial) : CheckedScalar Γ env signedInt (fun x => f x + g x) := by
  cases l <;> cases r
  · exact signedAdd a b safe
  · exact signedAdd a b.promote safe
  · exact signedAdd a.promote b safe
  · exact ⟨_, _, rfl, fun x => .byteAdd (a.evaluates x) (b.evaluates x)⟩

theorem byte_add_and_narrow (a : CheckedScalar Γ env unsignedByte f)
    (b : CheckedScalar Γ env unsignedByte g) (x : Input) :
    Model.wordValue (env x) (a.add b).tree.word = some (f x + g x) ∧
    Model.wordValue (env x) (a.add b).narrow.tree.word = some ((f x + g x) % 256) :=
  ⟨(a.add b).word_correct.2.2 x, (a.add b).narrow.word_correct.2.2 x⟩

theorem narrow_preserves (a : CheckedScalar Γ env signedInt f) (x : Input)
    (range : 0 ≤ f x ∧ f x ≤ 255) : Model.wordValue (env x) a.narrow.tree.word = some (f x) := by
  rw [a.narrow.word_correct.2.2 x]
  exact congrArg some (Int.emod_eq_of_lt range.1 (Int.lt_of_le_of_lt range.2 (by decide)))

end CheckedScalar

/-- Project a scalar lookup to the declared slots. An unrelated infinite
tail of the input map cannot impose an impossible target precondition. -/
def CheckedScalar.inScope (scope : List Type) (lookup : Nat → Option Int) : Nat → Option Int :=
  fun i => if i < scope.length then lookup i else none

theorem ScalarEval.inScope {scope : List Type} {lookup : Nat → Option Int}
    {k : Kind} {source : CExpr (ScopedDraft scope) (ScalarType k)} {t : Tree} {z : Int}
    (run : ScalarEval lookup k source t z) :
    ScalarEval (CheckedScalar.inScope scope lookup) k source t z := by
  induction run with
  | @signed env _ t h =>
    have same : CheckedScalar.inScope scope env.lookup = env.lookup := by
      funext i
      unfold CheckedScalar.inScope
      split
      · rfl
      · cases found : env.lookup i with
        | none => rfl
        | some x =>
          obtain ⟨lt,_⟩ := List.getElem?_eq_some_iff.mp (env.valid i x found).1
          contradiction
    rw [same]
    exact .signed t h
  | intTemp r init fits =>
    obtain ⟨lt,_⟩ := List.getElem?_eq_some_iff.mp r.declared
    exact .intTemp r ((ite_eq_left lt).trans init) fits
  | byteTemp r init range =>
    obtain ⟨lt,_⟩ := List.getElem?_eq_some_iff.mp r.declared
    exact .byteTemp r ((ite_eq_left lt).trans init) range
  | intLit x fits => exact .intLit x fits
  | byteLit n => exact .byteLit n
  | promote _ ih => exact .promote ih
  | narrow _ ih => exact .narrow ih
  | byteAdd _ _ l r => exact .byteAdd l r
  | neg _ fits ih => exact .neg ih fits
  | binary op _ _ h l r => exact .binary op l r h

end LeanC.Clight
