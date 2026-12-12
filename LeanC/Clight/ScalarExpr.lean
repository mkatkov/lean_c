import LeanC.Clight.ScalarModel
namespace LeanC.Clight
open IntegerModel FloatModel ScalarModel ScalarModel.ScalarObservation
open Model (bind1)

inductive ScalarDecl where
  | integer (d : IntegerDecl) | floating (fmt : BinaryFloatFormat)

def ScalarDecl.kind : ScalarDecl → ScalarKind
  | .integer d => .scalarInt d.kind | .floating fmt => .scalarFloat fmt

def ScalarDecl.type : ScalarDecl → Type
  | .integer d => d.type | .floating fmt => CFloatType fmt.size

instance (d : ScalarDecl) : IsCType d.type := by cases d <;> unfold ScalarDecl.type <;> infer_instance

def ScalarDecl.Value : ScalarDecl → Type
  | .integer _ => Int | .floating _ => FloatObservation

def ScalarDecl.observe : (d : ScalarDecl) → d.Value → ScalarObservation
  | .integer _, z => .integerResult z | .floating _, v => .floatResult v

/-- Typed leaves retain their original proofs. Casts and floating unary operators can nest on computed operands. -/
inductive ScalarTerm (Γ : Type u) [CContext Γ] : ScalarDecl → Type (u+1) where
  | integer {d} (a : IntegerTerm Γ d) : ScalarTerm Γ (.integer d)
  | floating {fmt} (a : FloatTerm Γ fmt) : ScalarTerm Γ (.floating fmt)
  | floatNeg {fmt} (a : ScalarTerm Γ (.floating fmt)) : ScalarTerm Γ (.floating fmt)
  | floatNot {fmt} (a : ScalarTerm Γ (.floating fmt)) : ScalarTerm Γ (.integer (.fixed .s32))
  | intCast (k : IntKind) {d} (a : ScalarTerm Γ (.integer d)) : ScalarTerm Γ (.integer (.fixed k))
  | floatCast (dst : BinaryFloatFormat) {src} (a : ScalarTerm Γ (.floating src)) : ScalarTerm Γ (.floating dst)
  | fromInteger (fmt : BinaryFloatFormat) {d} (a : ScalarTerm Γ (.integer d)) : ScalarTerm Γ (.floating fmt)
  | fromFloat (k : IntKind) {fmt} (a : ScalarTerm Γ (.floating fmt)) : ScalarTerm Γ (.integer (.fixed k))

namespace ScalarTerm
variable {Γ : Type u} [CContext Γ]

private def intCastWitness (k : IntKind) : (d : IntegerDecl) → ValidCast d.type (IntegerDecl.fixed k).type
  | .fixed _ => .integer k.size k.signed | .character => .charToInt k.size k.signed

def expr : {d : ScalarDecl} → ScalarTerm Γ d → CExpr Γ d.type
  | _, .integer a => a.expr
  | _, .floating a => a.expr
  | _, .floatNeg (fmt := fmt) a => .unop (In := CFloatType fmt.size) (Out := CFloatType fmt.size) CNegOp.neg a.expr
  | _, .floatNot (fmt := fmt) a => .unop (In := CFloatType fmt.size) (Out := CIntType .I32 true) CNotOp.not a.expr
  | _, .intCast k a => .cast a.expr (intCastWitness k _)
  | _, .floatCast fmt a => .cast a.expr (.floatFormat _ fmt)
  | _, .fromInteger fmt a => .cast a.expr (FloatTerm.castWitness _ fmt)
  | _, .fromFloat k a => .cast a.expr (.floatToInteger _ k.size k.signed)

def tree : {d : ScalarDecl} → ScalarTerm Γ d → ScalarTree
  | _, .integer a => .integerLeaf a.tree
  | _, .floating a => .floatingLeaf a.tree
  | _, .floatNeg a => .scalarUnary .floatNeg a.tree
  | _, .floatNot a => .scalarUnary .floatNot a.tree
  | _, .intCast k a => .scalarCast (.scalarInt k) a.tree
  | _, .floatCast fmt a => .scalarCast (.scalarFloat fmt) a.tree
  | _, .fromInteger fmt a => .scalarCast (.scalarFloat fmt) a.tree
  | _, .fromFloat k a => .scalarCast (.scalarInt k) a.tree

theorem tree_kind (a : ScalarTerm Γ d) : scalarKind a.tree = d.kind := by
  induction a with
  | integer i => exact congrArg ScalarKind.scalarInt i.tree_kind
  | floating f => cases f <;> rfl
  | floatNeg _ ih => exact ih
  | intCast | fromInteger | fromFloat | floatCast | floatNot => rfl

private def intTag (k : IntKind) := Char.ofNat (48 + kindNumber k)
private def floatTag : BinaryFloatFormat → Char | .binary32 => 'S' | .binary64 => 'D'

def chars : {d : ScalarDecl} → ScalarTerm Γ d → List Char
  | _, .integer a => 'I' :: a.tree.word.toList
  | _, .floating a => 'F' :: a.word.toList
  | _, .floatNeg a => 'N' :: a.chars
  | _, .floatNot a => '!' :: a.chars
  | _, .intCast k a => intTag k :: a.chars
  | _, .fromFloat k a => intTag k :: a.chars
  | _, .floatCast fmt a => floatTag fmt :: a.chars
  | _, .fromInteger fmt a => floatTag fmt :: a.chars
def word (a : ScalarTerm Γ d) := String.mk a.chars

theorem word_ascii (a : ScalarTerm Γ d) : a.chars.all (fun c => decide (c.toNat < 128)) = true := by
  induction a with
  | integer a => exact a.tree.word_ascii
  | floating a => exact a.word_ascii
  | floatNeg _ ih | floatNot _ ih => exact ih
  | intCast k _ ih | fromFloat k _ ih => cases k <;> exact ih
  | floatCast fmt _ ih | fromInteger fmt _ ih => cases fmt <;> exact ih

theorem decode_chars (a : ScalarTerm Γ d) : decodeScalarChars a.chars = some a.tree := by
  induction a with
  | integer a =>
    change bind1 _ (decodeInt a.tree.word) = _
    rw [IntegerModel.decode_word]; rfl
  | floating a =>
    change bind1 _ (decodeFloat a.word) = _
    rw [a.word_decodes]; rfl
  | floatNeg a ih =>
    change bind1 _ (decodeScalarChars a.chars) = _
    rw [ih]
    change addFloatUnary .floatNeg a.tree = _
    simp [addFloatUnary, tree_kind, ScalarDecl.kind, tree]
  | floatNot a ih =>
    change bind1 _ (decodeScalarChars a.chars) = _
    rw [ih]
    change addFloatUnary .floatNot a.tree = _
    simp [addFloatUnary, tree_kind, ScalarDecl.kind, tree]
  | intCast k a ih | fromFloat k a ih =>
    cases k <;> change bind1 _ (decodeScalarChars a.chars) = _ <;> rw [ih] <;> rfl
  | floatCast fmt a ih | fromInteger fmt a ih =>
    cases fmt <;> change bind1 _ (decodeScalarChars a.chars) = _ <;> rw [ih] <;> rfl

inductive Evaluates (env : IntegerBindings) : {d : ScalarDecl} → ScalarTerm Γ d → ScalarObservation → Prop
  | integer {d} {a : IntegerTerm Γ d} (h : a.Evaluates env z) : Evaluates env (.integer a) (.integerResult z)
  | floating {fmt} {a : FloatTerm Γ fmt} (h : a.Evaluates env v) : Evaluates env (.floating a) (.floatResult v)
  | floatNeg {fmt} {a : ScalarTerm Γ (.floating fmt)} (h : Evaluates env a (.floatResult v)) :
      Evaluates env (.floatNeg a) (.floatResult (negFloat fmt v))
  | floatNot {fmt} {a : ScalarTerm Γ (.floating fmt)} (h : Evaluates env a (.floatResult v)) :
      Evaluates env (.floatNot a) (.integerResult (notFloat fmt v))
  | intCast (k) {d} {a : ScalarTerm Γ (.integer d)} (h : Evaluates env a (.integerResult z)) :
      Evaluates env (.intCast k a) (.integerResult (convertInt k z))
  | fromInteger (fmt) {d} {a : ScalarTerm Γ (.integer d)} (h : Evaluates env a (.integerResult z)) :
      Evaluates env (.fromInteger fmt a) (.floatResult (integerObservation fmt z))
  | floatCast (dst) {src} {a : ScalarTerm Γ (.floating src)} (h : Evaluates env a (.floatResult v)) :
      Evaluates env (.floatCast dst a) (.floatResult (changeFormat src dst v))
  | fromFloat (k) {fmt} {a : ScalarTerm Γ (.floating fmt)} (h : Evaluates env a (.floatResult v))
      (defined : floatToInt fmt k v = some z) : Evaluates env (.fromFloat k a) (.integerResult z)

theorem Evaluates.correct {a : ScalarTerm Γ d} (h : a.Evaluates env v) : scalarMeaning env a.tree = some v := by
  induction h with
  | integer h => simp only [tree, scalarMeaning, h.correct, Model.bind1]
  | floating h => simp only [tree, scalarMeaning, h.correct, Model.bind1]
  | floatNeg _ ih | floatNot _ ih =>
    simp only [tree, scalarMeaning, ih, Model.bind1, tree_kind, ScalarDecl.kind, unaryObservation, evalFloatUnary]
  | intCast k _ ih | fromInteger k _ ih | floatCast k _ ih =>
    simp only [tree, scalarMeaning, ih, Model.bind1, tree_kind, ScalarDecl.kind, castObservation]
  | fromFloat k _ defn ih =>
    simp only [tree, scalarMeaning, ih, Model.bind1, tree_kind, ScalarDecl.kind, castObservation, defn]
end ScalarTerm

structure CheckedScalarExpr (Γ : Type u) [CContext Γ] {Input : Type v} (env : Input → IntegerBindings)
    (d : ScalarDecl) (value : Input → d.Value) where
  term : ScalarTerm Γ d
  evaluates : ∀ x, term.Evaluates (env x) (d.observe (value x))

variable {Γ : Type u} [CContext Γ] {Input : Type v} {env : Input → IntegerBindings}
def CheckedInteger.scalar (a : CheckedInteger Γ env d f) : CheckedScalarExpr Γ env (.integer d) f :=
  ⟨.integer a.term, fun x => .integer (a.evaluates x)⟩

def CheckedFloat.scalar (a : CheckedFloat Γ env fmt f) : CheckedScalarExpr Γ env (.floating fmt) f :=
  ⟨.floating a.term, fun x => .floating (a.evaluates x)⟩

namespace CheckedScalarExpr
def floatNeg (a : CheckedScalarExpr Γ env (.floating fmt) f) :
    CheckedScalarExpr Γ env (.floating fmt) (fun x => negFloat fmt (f x)) :=
  ⟨.floatNeg a.term, fun x => .floatNeg (a.evaluates x)⟩

def floatNot (a : CheckedScalarExpr Γ env (.floating fmt) f) :
    CheckedScalarExpr Γ env (.integer (.fixed .s32)) (fun x => notFloat fmt (f x)) :=
  ⟨.floatNot a.term, fun x => .floatNot (a.evaluates x)⟩

def intCast (k : IntKind) (a : CheckedScalarExpr Γ env (.integer d) f) :
    CheckedScalarExpr Γ env (.integer (.fixed k)) (fun x => convertInt k (f x)) :=
  ⟨.intCast k a.term, fun x => .intCast k (a.evaluates x)⟩

def toFloat (fmt : BinaryFloatFormat) (a : CheckedScalarExpr Γ env (.integer d) f) :
    CheckedScalarExpr Γ env (.floating fmt) (fun x => integerObservation fmt (f x)) :=
  ⟨.fromInteger fmt a.term, fun x => .fromInteger fmt (a.evaluates x)⟩

def floatCast (dst : BinaryFloatFormat) (a : CheckedScalarExpr Γ env (.floating src) f) :
    CheckedScalarExpr Γ env (.floating dst) (fun x => changeFormat src dst (f x)) :=
  ⟨.floatCast dst a.term, fun x => .floatCast dst (a.evaluates x)⟩

/-- For each admitted input the truncated value must fit the destination's conversion register. -/
def toInteger (k : IntKind) (a : CheckedScalarExpr Γ env (.floating fmt) f)
    (defined : ∀ x, (floatToInt fmt k (f x)).isSome := by intro; decide) :
    CheckedScalarExpr Γ env (.integer (.fixed k)) (fun x => (floatToInt fmt k (f x)).get (defined x)) :=
  ⟨.fromFloat k a.term, fun x => .fromFloat k (a.evaluates x) (Option.some_get (defined x)).symm⟩

/-- A destination-range proof gives the truncated mathematical value directly. -/
def toIntegerExact (k : IntKind) (a : CheckedScalarExpr Γ env (.floating fmt) f) (value : Input → Int)
    (truncated : ∀ x, truncateFloat fmt (f x) = some (value x)) (fits : ∀ x, InRange k (value x)) :
    CheckedScalarExpr Γ env (.integer (.fixed k)) value :=
  ⟨.fromFloat k a.term, fun x => .fromFloat k (a.evaluates x) (floatToInt_exact (truncated x) (fits x))⟩

theorem word_correct (a : CheckedScalarExpr Γ env d f) :
    decodeScalar a.term.word = some a.term.tree ∧ scalarKind a.term.tree = d.kind ∧
    ∀ x, scalarWordValue (env x) a.term.word = some (d.observe (f x)) := by
  refine ⟨a.term.decode_chars, a.term.tree_kind, fun x => ?_⟩
  change bind1 _ (decodeScalarChars a.term.chars) = _
  rw [a.term.decode_chars]
  exact (a.evaluates x).correct
end CheckedScalarExpr
end LeanC.Clight
