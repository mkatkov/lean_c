import LeanC.Clight.ScalarModel
namespace LeanC.Clight
open IntegerModel FloatModel ScalarModel ScalarModel.ScalarObservation
open Model (bind1 bind2)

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

/-- Values supplied at a scalar parameter position. Integer arguments
already satisfy their declared range. A floating argument carries every
bit of its declared format, including the sign of zero and NaN payload. -/
def ScalarDecl.Input : ScalarDecl → Type
  | .integer k => {z : Int // InRange k.kind z}
  | .floating fmt => BitVec fmt.width

def ScalarDecl.inputValue : (d : ScalarDecl) → d.Input → d.Value
  | .integer _, z => z.val
  | .floating _, bits => .bitPattern bits.toNat

/-- The representation used by field carriers and the partial heap.
Floating observations include both explicit IEEE bits and results rounded
from integers. Width restriction is the identity on every checked result. -/
def ScalarDecl.stored : (d : ScalarDecl) → d.Value → Int
  | .integer k, z => convertInt k.kind z
  | .floating f, z => convertInt (floatBitsKind f) (encodeClass f (observationClass f z))

/-- Package an already converted result for its typed parameter. The
same encoding is used for a store, including rounded floating results. -/
def ScalarDecl.asInput : (d : ScalarDecl) → d.Value → d.Input
  | .integer k, z => ⟨convertInt k.kind z,convert_range _ _⟩
  | .floating fmt, x => BitVec.ofInt fmt.width ((ScalarDecl.floating fmt).stored x)

abbrev ScalarDecl.Arguments (ds : List ScalarDecl) :=
  (j : Fin ds.length) → (ds.get j).Input

/-- Typed leaves retain their original proofs. Casts, unary operators and comparisons compose on computed operands. -/
inductive ScalarTerm (Γ : Type u) [CContext Γ] (ds : List ScalarDecl) : ScalarDecl → Type (u+1) where
  | parameter {d : ScalarDecl} (j : Fin ds.length) (kind : ds.get j = d)
      (declared : (CContext.bindings Γ)[j.val]? = some d.type) : ScalarTerm Γ ds d
  | integer {d} (a : IntegerTerm Γ d) : ScalarTerm Γ ds (.integer d)
  | floating {fmt} (a : FloatTerm Γ fmt) : ScalarTerm Γ ds (.floating fmt)
  | floatDivide {fmt} (l r : ScalarTerm Γ ds (.floating fmt)) : ScalarTerm Γ ds (.floating fmt)
  | floatRing (op : RingOp) {fmt} (l r : ScalarTerm Γ ds (.floating fmt)) : ScalarTerm Γ ds (.floating fmt)
  | floatCompare (op : CmpOp) {fmt} (l r : ScalarTerm Γ ds (.floating fmt)) : ScalarTerm Γ ds (.integer (.fixed .s32))
  | floatNeg {fmt} (a : ScalarTerm Γ ds (.floating fmt)) : ScalarTerm Γ ds (.floating fmt)
  | floatNot {fmt} (a : ScalarTerm Γ ds (.floating fmt)) : ScalarTerm Γ ds (.integer (.fixed .s32))
  | intCast (k : IntKind) {d} (a : ScalarTerm Γ ds (.integer d)) : ScalarTerm Γ ds (.integer (.fixed k))
  | floatCast (dst : BinaryFloatFormat) {src} (a : ScalarTerm Γ ds (.floating src)) : ScalarTerm Γ ds (.floating dst)
  | fromInteger (fmt : BinaryFloatFormat) {d} (a : ScalarTerm Γ ds (.integer d)) : ScalarTerm Γ ds (.floating fmt)
  | fromFloat (k : IntKind) {fmt} (a : ScalarTerm Γ ds (.floating fmt)) : ScalarTerm Γ ds (.integer (.fixed k))

namespace ScalarTerm
variable {Γ : Type u} [CContext Γ]

private def intCastWitness (k : IntKind) : (d : IntegerDecl) → ValidCast d.type (IntegerDecl.fixed k).type
  | .fixed _ => .integer k.size k.signed | .character => .charToInt k.size k.signed

private def comparisonExpr (op : CmpOp) (fmt : BinaryFloatFormat) (l r : CExpr Γ (CFloatType fmt.size)) :
    CExpr Γ CInt32Type :=
  let make {Op : Type} [IsCmpBinOp Op] (operator : Op) : CExpr Γ CInt32Type :=
    letI : BinOpSig Op (CFloatType fmt.size) CInt32Type := {}
    .binop operator l r
  match op with
  | .equalTo => make CEqOp.eq | .differentFrom => make CNeOp.ne
  | .lessThan => make CLtOp.lt | .atMost => make CLeOp.le
  | .greaterThan => make CGtOp.gt | .atLeast => make CGeOp.ge

private def arithmeticExpr {Op : Type} [IsArithBinOp Op] (operator : Op) (fmt : BinaryFloatFormat)
    (l r : CExpr Γ (CFloatType fmt.size)) : CExpr Γ (CFloatType fmt.size) :=
  letI : BinOpSig Op (CFloatType fmt.size) (CFloatType fmt.size) := {}
  .binop operator l r

private def ringExpr (op : RingOp) (fmt : BinaryFloatFormat) (l r : CExpr Γ (CFloatType fmt.size)) :
    CExpr Γ (CFloatType fmt.size) :=
  match op with
  | .sumOp => arithmeticExpr CAddOp.add fmt l r
  | .differenceOp => arithmeticExpr CSubOp.sub fmt l r
  | .productOp => arithmeticExpr CMulOp.mul fmt l r

def expr {ds} : {d : ScalarDecl} → ScalarTerm Γ ds d → CExpr Γ d.type
  | _, .parameter j _ declared => .var ⟨j.val,declared⟩
  | _, .floatDivide l r => arithmeticExpr CDivOp.div _ l.expr r.expr
  | _, .floatRing op l r => ringExpr op _ l.expr r.expr
  | _, .floatCompare op l r => comparisonExpr op _ l.expr r.expr
  | _, .integer a => a.expr
  | _, .floating a => a.expr
  | _, .floatNeg (fmt := fmt) a => .unop (In := CFloatType fmt.size) (Out := CFloatType fmt.size) CNegOp.neg a.expr
  | _, .floatNot (fmt := fmt) a => .unop (In := CFloatType fmt.size) (Out := CIntType .I32 true) CNotOp.not a.expr
  | _, .intCast k a => .cast a.expr (intCastWitness k _)
  | _, .floatCast fmt a => .cast a.expr (.floatFormat _ fmt)
  | _, .fromInteger fmt a => .cast a.expr (FloatTerm.castWitness _ fmt)
  | _, .fromFloat k a => .cast a.expr (.floatToInteger _ k.size k.signed)

def tree : {d : ScalarDecl} → ScalarTerm Γ [] d → ScalarTree
  | _, .parameter j _ _ => Fin.elim0 j
  | _, .floatDivide l r => .scalarDivide l.tree r.tree
  | _, .floatRing op l r => .scalarRing op l.tree r.tree
  | _, .floatCompare op l r => .scalarCompare op l.tree r.tree
  | _, .integer a => .integerLeaf a.tree
  | _, .floating a => .floatingLeaf a.tree
  | _, .floatNeg a => .scalarUnary .floatNeg a.tree
  | _, .floatNot a => .scalarUnary .floatNot a.tree
  | _, .intCast k a => .scalarCast (.scalarInt k) a.tree
  | _, .floatCast fmt a => .scalarCast (.scalarFloat fmt) a.tree
  | _, .fromInteger fmt a => .scalarCast (.scalarFloat fmt) a.tree
  | _, .fromFloat k a => .scalarCast (.scalarInt k) a.tree

theorem tree_kind (a : ScalarTerm Γ [] d) : scalarKind a.tree = d.kind := by
  induction a with
  | parameter j => exact Fin.elim0 j
  | integer i => exact congrArg ScalarKind.scalarInt i.tree_kind
  | floating f => cases f <;> rfl
  | @floatRing op fmt l r il ir | @floatDivide fmt l r il ir => cases fmt <;> simp only [tree, scalarKind, il, ir] <;> rfl
  | floatNeg _ ih => exact ih
  | intCast | fromInteger | fromFloat | floatCast | floatNot | floatCompare => rfl

private def intTag (k : IntKind) := Char.ofNat (48 + kindNumber k)
private def floatTag : BinaryFloatFormat → Char | .binary32 => 'S' | .binary64 => 'D'

private def packetTag (c : Char) : IntTree := .intLit .u8 c.toNat
private def packetOp (c : Char) (a : IntTree) : IntTree := .intBit .bitOr (packetTag c) a

private def floatingPacket : {fmt : BinaryFloatFormat} → FloatTerm Γ fmt → IntTree
  | fmt, .literal a => .intBit .bitAnd (packetTag (match fmt with | .binary32 => 'f' | .binary64 => 'd'))
      (.intLit (floatBitsKind fmt) a.bits.toNat)
  | fmt, .fromInteger _ a => .intBit .bitAnd (packetTag (match fmt with | .binary32 => 'F' | .binary64 => 'D')) a.tree

private theorem floatingPacket_decodes (a : FloatTerm Γ fmt) : decodeScalarPacket (floatingPacket a) = some (.floatingLeaf a.tree) := by
  cases a with
  | fromInteger a => cases fmt <;> rfl
  | literal a =>
    have h := a.word_correct.2
    unfold floatLiteralBits FloatLiteral.word at h
    rw [IntegerModel.decode_word] at h
    simp only [bind1] at h
    cases fmt <;> change bind1 _ (bind1 _ (readFloatBits _ _)) = _ <;> rw [h] <;> rfl

private def packet : {d : ScalarDecl} → ScalarTerm Γ [] d → IntTree
  | _, .parameter j _ _ => Fin.elim0 j
  | _, .integer a => .intUnary .opposite a.tree
  | _, .floating a => floatingPacket a
  | _, .floatDivide l r => .intDiv .quotient l.packet r.packet
  | _, .floatRing op l r => .intRing op l.packet r.packet
  | _, .floatCompare op l r => .intCompare op l.packet r.packet
  | _, .floatNeg a => packetOp 'N' a.packet
  | _, .floatNot a => packetOp '!' a.packet
  | _, .intCast k a | _, .fromFloat k a => packetOp (intTag k) a.packet
  | _, .floatCast fmt a | _, .fromInteger fmt a => packetOp (floatTag fmt) a.packet

private theorem packet_decodes (a : ScalarTerm Γ [] d) : decodeScalarPacket a.packet = some a.tree := by
  induction a with
  | parameter j => exact Fin.elim0 j
  | integer a => rfl
  | floating a => exact floatingPacket_decodes a
  | floatCompare op l r il ir | floatRing op l r il ir | floatDivide l r il ir =>
    change bind2 _ (decodeScalarPacket l.packet) (decodeScalarPacket r.packet) = _
    rw [il, ir]
    simp [bind2, addFloatCompare, addFloatBinary, tree_kind, ScalarDecl.kind, tree]
  | floatNeg a ih =>
    change bind1 _ (decodeScalarPacket a.packet) = _
    rw [ih]
    change addFloatUnary .floatNeg a.tree = _
    simp [addFloatUnary, tree_kind, ScalarDecl.kind, tree]
  | floatNot a ih =>
    change bind1 _ (decodeScalarPacket a.packet) = _
    rw [ih]
    change addFloatUnary .floatNot a.tree = _
    simp [addFloatUnary, tree_kind, ScalarDecl.kind, tree]
  | intCast k a ih | fromFloat k a ih =>
    cases k <;> change bind1 _ (decodeScalarPacket a.packet) = _ <;> rw [ih] <;> rfl
  | floatCast fmt a ih | fromInteger fmt a ih =>
    cases fmt <;> change bind1 _ (decodeScalarPacket a.packet) = _ <;> rw [ih] <;> rfl

def chars : {d : ScalarDecl} → ScalarTerm Γ [] d → List Char
  | _, .parameter j _ _ => Fin.elim0 j
  | _, .floatDivide l r => 'B' :: (IntTree.intDiv .quotient l.packet r.packet).word.toList
  | _, .floatRing op l r => 'B' :: (IntTree.intRing op l.packet r.packet).word.toList
  | _, .floatCompare op l r => 'B' :: (IntTree.intCompare op l.packet r.packet).word.toList
  | _, .integer a => 'I' :: a.tree.word.toList
  | _, .floating a => 'F' :: a.word.toList
  | _, .floatNeg a => 'N' :: a.chars
  | _, .floatNot a => '!' :: a.chars
  | _, .intCast k a => intTag k :: a.chars
  | _, .fromFloat k a => intTag k :: a.chars
  | _, .floatCast fmt a => floatTag fmt :: a.chars
  | _, .fromInteger fmt a => floatTag fmt :: a.chars
def word (a : ScalarTerm Γ [] d) := String.ofList a.chars

theorem word_ascii (a : ScalarTerm Γ [] d) : a.chars.all (fun c => decide (c.toNat < 128)) = true := by
  induction a with
  | parameter j => exact Fin.elim0 j
  | floatDivide l r _ _ => exact (IntTree.intDiv .quotient l.packet r.packet).word_ascii
  | floatRing op l r _ _ => exact (IntTree.intRing op l.packet r.packet).word_ascii
  | floatCompare op l r _ _ => exact (IntTree.intCompare op l.packet r.packet).word_ascii
  | integer a => exact a.tree.word_ascii
  | floating a => exact a.word_ascii
  | floatNeg _ ih | floatNot _ ih => exact ih
  | intCast k _ ih | fromFloat k _ ih => cases k <;> exact ih
  | floatCast fmt _ ih | fromInteger fmt _ ih => cases fmt <;> exact ih

theorem decode_chars (a : ScalarTerm Γ [] d) : decodeScalarChars a.chars = some a.tree := by
  induction a with
  | parameter j => exact Fin.elim0 j
  | floatDivide l r _ _ =>
    change bind1 decodeScalarPacket (decodeInt (String.ofList (IntTree.intDiv .quotient l.packet r.packet).word.toList)) = _
    rw [String.ofList_toList, IntegerModel.decode_word]
    exact packet_decodes (.floatDivide l r)
  | floatRing op l r _ _ =>
    change bind1 decodeScalarPacket (decodeInt (String.ofList (IntTree.intRing op l.packet r.packet).word.toList)) = _
    rw [String.ofList_toList, IntegerModel.decode_word]
    exact packet_decodes (.floatRing op l r)
  | floatCompare op l r _ _ =>
    change bind1 decodeScalarPacket (decodeInt (String.ofList (IntTree.intCompare op l.packet r.packet).word.toList)) = _
    rw [String.ofList_toList, IntegerModel.decode_word]
    exact packet_decodes (.floatCompare op l r)
  | integer a =>
    change bind1 _ (decodeInt (String.ofList a.tree.word.toList)) = _
    rw [String.ofList_toList, IntegerModel.decode_word]; rfl
  | floating a =>
    change bind1 _ (decodeFloat (String.ofList a.word.toList)) = _
    rw [String.ofList_toList, a.word_decodes]; rfl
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

inductive EvaluatesIn (target : FloatTarget) (env : IntegerBindings) {ds : List ScalarDecl}
    (args : ScalarDecl.Arguments ds) : {d : ScalarDecl} → ScalarTerm Γ ds d → ScalarObservation → Prop
  | parameter {d} (j : Fin ds.length) {kind : ds.get j = d} {declared obs}
      (read : obs = (ds.get j).observe ((ds.get j).inputValue (args j))) :
      EvaluatesIn target env args (.parameter j kind declared) obs
  | integer {d} {a : IntegerTerm Γ d} (h : a.Evaluates env z) : EvaluatesIn target env args (.integer a) (.integerResult z)
  | floating {fmt} {a : FloatTerm Γ fmt} (h : a.Evaluates env v) : EvaluatesIn target env args (.floating a) (.floatResult v)
  | floatDivide {fmt} {l r : ScalarTerm Γ ds (.floating fmt)}
      (hl : EvaluatesIn target env args l (.floatResult x)) (hr : EvaluatesIn target env args r (.floatResult y)) :
      EvaluatesIn target env args (.floatDivide l r) (.floatResult (floatQuotientFor target fmt x y))
  | floatRing (op : RingOp) {fmt} {l r : ScalarTerm Γ ds (.floating fmt)}
      (hl : EvaluatesIn target env args l (.floatResult x)) (hr : EvaluatesIn target env args r (.floatResult y)) :
      EvaluatesIn target env args (.floatRing op l r) (.floatResult (FloatModel.floatRingFor target op fmt x y))
  | floatCompare (op : CmpOp) {fmt} {l r : ScalarTerm Γ ds (.floating fmt)}
      (hl : EvaluatesIn target env args l (.floatResult x)) (hr : EvaluatesIn target env args r (.floatResult y)) :
      EvaluatesIn target env args (.floatCompare op l r) (.integerResult (compareFloat op fmt x y))
  | floatNeg {fmt} {a : ScalarTerm Γ ds (.floating fmt)} (h : EvaluatesIn target env args a (.floatResult v)) :
      EvaluatesIn target env args (.floatNeg a) (.floatResult (negFloat fmt v))
  | floatNot {fmt} {a : ScalarTerm Γ ds (.floating fmt)} (h : EvaluatesIn target env args a (.floatResult v)) :
      EvaluatesIn target env args (.floatNot a) (.integerResult (notFloat fmt v))
  | intCast (k) {d} {a : ScalarTerm Γ ds (.integer d)} (h : EvaluatesIn target env args a (.integerResult z)) :
      EvaluatesIn target env args (.intCast k a) (.integerResult (convertInt k z))
  | fromInteger (fmt) {d} {a : ScalarTerm Γ ds (.integer d)} (h : EvaluatesIn target env args a (.integerResult z)) :
      EvaluatesIn target env args (.fromInteger fmt a) (.floatResult (integerObservation fmt z))
  | floatCast (dst) {src} {a : ScalarTerm Γ ds (.floating src)} (h : EvaluatesIn target env args a (.floatResult v)) :
      EvaluatesIn target env args (.floatCast dst a) (.floatResult (changeFormat src dst v))
  | fromFloat (k) {fmt} {a : ScalarTerm Γ ds (.floating fmt)} (h : EvaluatesIn target env args a (.floatResult v))
      (defined : floatToInt fmt k v = some z) : EvaluatesIn target env args (.fromFloat k a) (.integerResult z)


/-- Determinism is a property of the source derivation for a fixed tuple.
It does not require a target state or a serialized expression. -/
theorem EvaluatesIn.unique {ds} {args : ScalarDecl.Arguments ds} {a : ScalarTerm Γ ds d}
    (left : a.EvaluatesIn target env args x) (right : a.EvaluatesIn target env args y) : x = y := by
  induction left generalizing y with
  | parameter _ eq =>
    cases right with
    | parameter _ other => exact eq.trans other.symm
  | integer h =>
    cases right with
    | integer r => exact congrArg integerResult (Option.some.inj (h.correct.symm.trans r.correct))
  | floating h =>
    cases right with
    | floating r => exact congrArg floatResult (Option.some.inj (h.correct.symm.trans r.correct))
  | floatDivide _ _ l r | floatRing _ _ _ l r | floatCompare _ _ _ l r =>
    cases right
    rename_i first second
    cases l first
    cases r second
    rfl
  | floatNeg _ ih | floatNot _ ih | floatCast _ _ ih | intCast _ _ ih | fromInteger _ _ ih =>
    cases right
    rename_i other
    cases ih other
    rfl
  | fromFloat _ _ defined ih =>
    cases right with
    | fromFloat _ other ok =>
      cases ih other
      cases Option.some.inj (defined.symm.trans ok)
      rfl

abbrev Evaluates (target : FloatTarget) (env : IntegerBindings) {d} (a : ScalarTerm Γ [] d) :=
  EvaluatesIn target env (ds := []) (fun j => Fin.elim0 j) a

theorem Evaluates.correct {a : ScalarTerm Γ [] d} (h : a.Evaluates target env v) : scalarMeaningFor target env a.tree = some v := by
  induction h with
  | parameter j => exact Fin.elim0 j
  | integer h => simp only [tree, scalarMeaningFor, h.correct, Model.bind1]
  | floating h => simp only [tree, scalarMeaningFor, h.correct, Model.bind1]
  | @floatCompare x y op fmt l r _ _ il ir | @floatRing x y op fmt l r _ _ il ir
  | @floatDivide x y fmt l r _ _ il ir =>
    cases fmt <;> simp only [tree, scalarMeaningFor, il, ir, bind2, tree_kind, ScalarDecl.kind, compareObservation, ringObservationFor, arithmeticObservation]
    all_goals rfl
  | floatNeg _ ih | floatNot _ ih =>
    simp only [tree, scalarMeaningFor, ih, Model.bind1, tree_kind, ScalarDecl.kind, unaryObservation, evalFloatUnary]
  | intCast k _ ih | fromInteger k _ ih | floatCast k _ ih =>
    simp only [tree, scalarMeaningFor, ih, Model.bind1, tree_kind, ScalarDecl.kind, castObservation]
  | fromFloat k _ defn ih =>
    simp only [tree, scalarMeaningFor, ih, Model.bind1, tree_kind, ScalarDecl.kind, castObservation, defn]
end ScalarTerm

/-- Select one of the existing scalar operations after both operands
have reached the same precision. The choice fixes the result type. -/
inductive BinaryFloat (fmt : BinaryFloatFormat) : ScalarDecl → Type where
  | ring (op : RingOp) : BinaryFloat fmt (.floating fmt)
  | divide : BinaryFloat fmt (.floating fmt)
  | compare (op : CmpOp) : BinaryFloat fmt (.integer (.fixed .s32))

namespace BinaryFloat
variable {Γ : Type u} [CContext Γ] {fmt : BinaryFloatFormat} {d : ScalarDecl}

def source (op : BinaryFloat fmt d) (l r : CExpr Γ (CFloatType fmt.size)) : CExpr Γ d.type :=
  match op with
  | .ring f => ScalarTerm.ringExpr f fmt l r
  | .divide => ScalarTerm.arithmeticExpr CDivOp.div fmt l r
  | .compare f => ScalarTerm.comparisonExpr f fmt l r

def value (op : BinaryFloat fmt d) (x y : FloatObservation) : d.Value :=
  match op with
  | .ring f => floatRingFor .x86_64 f fmt x y
  | .divide => floatQuotientFor .x86_64 fmt x y
  | .compare f => compareFloat f fmt x y

def term (op : BinaryFloat fmt d) (l r : ScalarTerm Γ [] (.floating fmt)) : ScalarTerm Γ [] d :=
  match op with
  | .ring f => .floatRing f l r
  | .divide => .floatDivide l r
  | .compare f => .floatCompare f l r

/-- On scalar terms the operation recovers the same LeanC expression
and mathematical observation as the pure evaluation judgment. -/
theorem agrees (op : BinaryFloat fmt d) {env : IntegerBindings} {x y}
    {l r : ScalarTerm Γ [] (.floating fmt)}
    (left : l.Evaluates .x86_64 env (.floatResult x))
    (right : r.Evaluates .x86_64 env (.floatResult y)) :
    (op.term l r).expr = op.source l.expr r.expr ∧
      (op.term l r).Evaluates .x86_64 env (d.observe (op.value x y)) := by
  cases op with
  | ring f => exact ⟨rfl,.floatRing f left right⟩
  | divide => exact ⟨rfl,.floatDivide left right⟩
  | compare f => exact ⟨rfl,.floatCompare f left right⟩

end BinaryFloat

structure CheckedScalarExpr (Γ : Type u) [CContext Γ] {Input : Type v} (env : Input → IntegerBindings)
    (d : ScalarDecl) (value : Input → d.Value) (target : FloatTarget := .x86_64)
    (ds : List ScalarDecl := []) (args : Input → ScalarDecl.Arguments ds := by exact fun _ j => Fin.elim0 j) where
  term : ScalarTerm Γ ds d
  evaluates : ∀ x, term.EvaluatesIn target (env x) (args x) (d.observe (value x))

variable {Γ : Type u} [CContext Γ] {Input : Type v} {env : Input → IntegerBindings}
def CheckedInteger.inFrame (a : CheckedInteger Γ env d f)
    {ds : List ScalarDecl} (args : Input → ScalarDecl.Arguments ds) (target : FloatTarget := .x86_64) :
    CheckedScalarExpr Γ env (.integer d) f target ds args :=
  ⟨.integer a.term, fun x => .integer (a.evaluates x)⟩

def CheckedFloat.inFrame (a : CheckedFloat Γ env fmt f)
    {ds : List ScalarDecl} (args : Input → ScalarDecl.Arguments ds) (target : FloatTarget := .x86_64) :
    CheckedScalarExpr Γ env (.floating fmt) f target ds args :=
  ⟨.floating a.term, fun x => .floating (a.evaluates x)⟩

def CheckedInteger.scalar (a : CheckedInteger Γ env d f) (target : FloatTarget := .x86_64) :
    CheckedScalarExpr Γ env (.integer d) f target :=
  a.inFrame (ds := []) (fun _ j => Fin.elim0 j) target

def CheckedFloat.scalar (a : CheckedFloat Γ env fmt f) (target : FloatTarget := .x86_64) :
    CheckedScalarExpr Γ env (.floating fmt) f target :=
  a.inFrame (ds := []) (fun _ j => Fin.elim0 j) target

namespace CheckedScalarExpr
variable {target : FloatTarget} {ds : List ScalarDecl} {args : Input → ScalarDecl.Arguments ds}
def floatNeg (a : CheckedScalarExpr Γ env (.floating fmt) f target ds args) :
    CheckedScalarExpr Γ env (.floating fmt) (fun x => negFloat fmt (f x)) target ds args :=
  ⟨.floatNeg a.term, fun x => .floatNeg (a.evaluates x)⟩

def floatNot (a : CheckedScalarExpr Γ env (.floating fmt) f target ds args) :
    CheckedScalarExpr Γ env (.integer (.fixed .s32)) (fun x => notFloat fmt (f x)) target ds args :=
  ⟨.floatNot a.term, fun x => .floatNot (a.evaluates x)⟩

def intCast (k : IntKind) (a : CheckedScalarExpr Γ env (.integer d) f target ds args) :
    CheckedScalarExpr Γ env (.integer (.fixed k)) (fun x => convertInt k (f x)) target ds args :=
  ⟨.intCast k a.term, fun x => .intCast k (a.evaluates x)⟩

def toFloat (fmt : BinaryFloatFormat) (a : CheckedScalarExpr Γ env (.integer d) f target ds args) :
    CheckedScalarExpr Γ env (.floating fmt) (fun x => integerObservation fmt (f x)) target ds args :=
  ⟨.fromInteger fmt a.term, fun x => .fromInteger fmt (a.evaluates x)⟩

def floatCast (dst : BinaryFloatFormat) (a : CheckedScalarExpr Γ env (.floating src) f target ds args) :
    CheckedScalarExpr Γ env (.floating dst) (fun x => changeFormat src dst (f x)) target ds args :=
  ⟨.floatCast dst a.term, fun x => .floatCast dst (a.evaluates x)⟩

/-- Compare both operands at their common Clight floating type. -/
def floatCompare (op : CmpOp) (a : CheckedScalarExpr Γ env (.floating src) f target ds args)
    (b : CheckedScalarExpr Γ env (.floating dst) g target ds args) :
    CheckedScalarExpr Γ env (.integer (.fixed .s32)) (fun x => compareFormats op src dst (f x) (g x)) target ds args :=
  let fmt := commonFloatFormat src dst
  let l := a.floatCast fmt
  let r := b.floatCast fmt
  ⟨.floatCompare op l.term r.term, fun x => .floatCompare op (l.evaluates x) (r.evaluates x)⟩

/-- Rounded addition, subtraction or multiplication in the common floating format. -/
def floatArithmetic (op : RingOp) (a : CheckedScalarExpr Γ env (.floating src) f target ds args)
    (b : CheckedScalarExpr Γ env (.floating dst) g target ds args) :
    CheckedScalarExpr Γ env (.floating (commonFloatFormat src dst)) (fun x => floatRingFormatsFor target op src dst (f x) (g x)) target ds args :=
  let fmt := commonFloatFormat src dst
  let l := a.floatCast fmt
  let r := b.floatCast fmt
  ⟨.floatRing op l.term r.term, fun x => .floatRing op (l.evaluates x) (r.evaluates x)⟩

/-- IEEE division is defined for both signed zeros, infinities and NaNs as operands. -/
def floatDivide (a : CheckedScalarExpr Γ env (.floating src) f target ds args) (b : CheckedScalarExpr Γ env (.floating dst) g target ds args) :
    CheckedScalarExpr Γ env (.floating (commonFloatFormat src dst)) (fun x => floatQuotientFormatsFor target src dst (f x) (g x)) target ds args :=
  let fmt := commonFloatFormat src dst
  let l := a.floatCast fmt
  let r := b.floatCast fmt
  ⟨.floatDivide l.term r.term, fun x => .floatDivide (l.evaluates x) (r.evaluates x)⟩

/-- For each admitted input the truncated value must fit the destination's conversion register. -/
def toInteger (k : IntKind) (a : CheckedScalarExpr Γ env (.floating fmt) f target ds args)
    (defined : ∀ x, (floatToInt fmt k (f x)).isSome := by intro; decide) :
    CheckedScalarExpr Γ env (.integer (.fixed k)) (fun x => (floatToInt fmt k (f x)).get (defined x)) target ds args :=
  ⟨.fromFloat k a.term, fun x => .fromFloat k (a.evaluates x) (Option.some_get (defined x)).symm⟩

/-- A destination-range proof gives the truncated mathematical value directly. -/
def toIntegerExact (k : IntKind) (a : CheckedScalarExpr Γ env (.floating fmt) f target ds args) (value : Input → Int)
    (truncated : ∀ x, truncateFloat fmt (f x) = some (value x)) (fits : ∀ x, InRange k (value x)) :
    CheckedScalarExpr Γ env (.integer (.fixed k)) value target ds args :=
  ⟨.fromFloat k a.term, fun x => .fromFloat k (a.evaluates x) (floatToInt_exact (truncated x) (fits x))⟩

theorem evaluates_iff {d : ScalarDecl} {f : Input → d.Value}
    (a : CheckedScalarExpr Γ env d f target ds args) (i : Input) (v : d.Value) :
    a.term.EvaluatesIn target (env i) (args i) (d.observe v) ↔ v = f i := by
  refine ⟨fun h => ?_,by rintro rfl; exact a.evaluates i⟩
  have eq := h.unique (a.evaluates i)
  cases d <;> cases eq <;> rfl

theorem word_correct (a : CheckedScalarExpr Γ env d f target) :
    decodeScalar a.term.word = some a.term.tree ∧ scalarKind a.term.tree = d.kind ∧
    ∀ x, scalarWordValueFor target (env x) a.term.word = some (d.observe (f x)) := by
  have decoded : decodeScalar a.term.word = some a.term.tree := by
    change decodeScalarChars (String.ofList a.term.chars).toList = _
    rw [String.toList_ofList, a.term.decode_chars]
  refine ⟨decoded, a.term.tree_kind, fun x => ?_⟩
  rw [scalarWordValueFor, decoded]
  exact ScalarTerm.Evaluates.correct (a.evaluates x)
end CheckedScalarExpr
end LeanC.Clight
