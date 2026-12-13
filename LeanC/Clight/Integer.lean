import LeanC.Clight.IntegerDivision
import LeanC.Clight.IntegerBits

namespace LeanC.Clight
open IntegerModel IntegerModel.IntKind

def IntegerModel.IntKind.size : IntKind → CIntSize
  | s8 | u8 => .I8 | s16 | u16 => .I16 | s32 | u32 => .I32 | s64 | u64 => .I64

def IntegerModel.IntKind.signed : IntKind → Bool
  | s8 | s16 | s32 | s64 => true | _ => false

def IntegerModel.IntKind.ofCType : CIntSize → Bool → IntKind
  | .I8, true => .s8 | .I8, false => .u8 | .I16, true => .s16 | .I16, false => .u16
  | .I32, true => .s32 | .I32, false => .u32 | .I64, true => .s64 | .I64, false => .u64

/-- The source distinguishes a character from a fixed-width integer. Clight
uses the unsigned byte representation for plain char on this target. -/
inductive IntegerDecl where
  | fixed (k : IntKind)
  | character

def IntegerDecl.kind : IntegerDecl → IntKind
  | .fixed k => k | .character => u8

def IntegerDecl.type : IntegerDecl → Type
  | .fixed k => CIntType k.size k.signed | .character => CCharType Unit

theorem promoted_type (k : IntKind) :
    PromotedInteger k.size k.signed = (IntegerDecl.fixed (promoteInt k)).type := by
  cases k <;> rfl

theorem common_self_type (k : IntKind) :
    PromotedInteger k.size k.signed = (IntegerDecl.fixed (commonInt k k)).type := by
  cases k <;> rfl

instance (d : IntegerDecl) : IsCType d.type := by cases d <;> unfold IntegerDecl.type <;> infer_instance

theorem integer_literal_range (k : IntKind) (z : Int) :
    intFits k.size k.signed z = true ↔ InRange k z := by
  have bounds : intMinMax k.size k.signed = (lowerBound k, lowerBound k + span k - 1) := by
    cases k <;> rfl
  simp [intFits, bounds, InRange, Int.le_sub_one_iff]

theorem promote_idem (a : IntKind) : promoteInt (promoteInt a) = promoteInt a := by
  cases a <;> rfl

theorem common_promoted (a b : IntKind) : promoteInt (commonInt a b) = commonInt a b := by
  cases a <;> cases b <;> rfl

private theorem common_self {k : IntKind} (h : promoteInt k = k) : commonInt k k = k := by
  cases k <;> first | rfl | contradiction

private theorem character_range (c : UInt8) : InRange u8 c.toNat :=
  ⟨Int.natCast_nonneg _, Int.ofNat_lt.mpr c.toFin.isLt⟩

abbrev IntegerBindings := Nat → Option (IntKind × Int)

/-- A scoped term has one source expression and one lowering tree. Every
constructor determines both, even for an empty family of inputs. -/
inductive IntegerTerm (Γ : Type u) [CContext Γ] : IntegerDecl → Type (u+1) where
  | literal (k : IntKind) (z : Int) (fits : InRange k z) : IntegerTerm Γ (.fixed k)
  | character (c : UInt8) : IntegerTerm Γ .character
  | temp {d : IntegerDecl} (ref : CVarRef Γ d.type) : IntegerTerm Γ d
  | cast (dst : IntKind) {src} (a : IntegerTerm Γ src) : IntegerTerm Γ (.fixed dst)
  | ring (op : RingOp) (k : IntKind) (wide : promoteInt k = k)
      (left right : IntegerTerm Γ (.fixed k)) : IntegerTerm Γ (.fixed k)
  | division (op : DivOp) (k : IntKind) (wide : promoteInt k = k)
      (left right : IntegerTerm Γ (.fixed k)) : IntegerTerm Γ (.fixed k)
  | unary (op : UnaryIntOp) (k : IntKind) (wide : promoteInt k = k)
      (arg : IntegerTerm Γ (.fixed k)) : IntegerTerm Γ (.fixed (unaryResultKind op k))
  | bitwise (op : BitOp) (k : IntKind) (wide : promoteInt k = k)
      (left right : IntegerTerm Γ (.fixed k)) : IntegerTerm Γ (.fixed k)
  | compare (op : CmpOp) (k : IntKind) (wide : promoteInt k = k)
      (left right : IntegerTerm Γ (.fixed k)) : IntegerTerm Γ (.fixed s32)
  | shift (op : ShiftOp) (k j : IntKind) (wide : promoteInt k = k)
      (left : IntegerTerm Γ (.fixed k)) (right : IntegerTerm Γ (.fixed j)) : IntegerTerm Γ (.fixed k)

namespace IntegerTerm
variable {Γ : Type u} [CContext Γ]

def ringExpr (op : RingOp) (k : IntKind) (wide : promoteInt k = k)
    (l r : CExpr Γ (IntegerDecl.fixed k).type) : CExpr Γ (IntegerDecl.fixed k).type := by
  cases k <;> try contradiction
  all_goals simp only [IntegerDecl.type, IntKind.size, IntKind.signed] at l r ⊢
  all_goals cases op with
    | sumOp => exact .binop CAddOp.add l r
    | differenceOp => exact .binop CSubOp.sub l r
    | productOp => exact .binop CMulOp.mul l r

def divisionExpr (op : DivOp) (k : IntKind) (wide : promoteInt k = k)
    (l r : CExpr Γ (IntegerDecl.fixed k).type) : CExpr Γ (IntegerDecl.fixed k).type := by
  cases k <;> try contradiction
  all_goals simp only [IntegerDecl.type, IntKind.size, IntKind.signed] at l r ⊢
  all_goals cases op with
  | quotient => exact .binop CDivOp.div l r
  | remainder => exact .binop CModOp.mod l r

def unaryExpr (op : UnaryIntOp) (k : IntKind) (wide : promoteInt k = k) (a : CExpr Γ (IntegerDecl.fixed k).type) :
    CExpr Γ (IntegerDecl.fixed (unaryResultKind op k)).type := by
  cases k <;> try contradiction
  all_goals
    cases op <;> simp only [unaryResultKind, IntegerDecl.type, IntKind.size, IntKind.signed] at a ⊢
    case opposite => exact .unop CNegOp.neg a
    case complement => exact .unop CBnotOp.bnot a
    case logicalNot => exact .unop CNotOp.not a

def bitExpr (op : BitOp) (k : IntKind) (wide : promoteInt k = k)
    (l r : CExpr Γ (IntegerDecl.fixed k).type) : CExpr Γ (IntegerDecl.fixed k).type := by
  cases k <;> try contradiction
  all_goals simp only [IntegerDecl.type, IntKind.size, IntKind.signed] at l r ⊢
  all_goals cases op with
  | bitAnd => exact .binop CAndOp.and l r
  | bitOr => exact .binop COrOp.or l r
  | bitXor => exact .binop CXorOp.xor l r

def comparisonExpr (op : CmpOp) (k : IntKind)
    (l r : CExpr Γ (IntegerDecl.fixed k).type) : CExpr Γ CInt32Type := by
  simp only [IntegerDecl.type] at l r
  cases op with
  | equalTo => exact .binop CEqOp.eq l r
  | differentFrom => exact .binop CNeOp.ne l r
  | lessThan => exact .binop CLtOp.lt l r
  | atMost => exact .binop CLeOp.le l r
  | greaterThan => exact .binop CGtOp.gt l r
  | atLeast => exact .binop CGeOp.ge l r

def shiftExpr (op : ShiftOp) (k j : IntKind) (wide : promoteInt k = k)
    (l : CExpr Γ (IntegerDecl.fixed k).type) (r : CExpr Γ (IntegerDecl.fixed j).type) :
    CExpr Γ (IntegerDecl.fixed k).type := by
  cases k <;> try contradiction
  all_goals simp only [IntegerDecl.type, IntKind.size, IntKind.signed] at l r ⊢
  all_goals cases op with
    | shiftLeft => exact .shift CShlOp.shl l r
    | shiftRight => exact .shift CShrOp.shr l r

def expr : {d : IntegerDecl} → IntegerTerm Γ d → CExpr Γ d.type
  | _, .literal k z fits => .lit (.intLit k.size k.signed z rfl) ((integer_literal_range k z).mpr fits)
  | _, .character c => .lit (.charLit c rfl) rfl
  | _, .temp ref => .var ref
  | _, .ring op k h l r => ringExpr op k h l.expr r.expr
  | _, .division op k h l r => divisionExpr op k h l.expr r.expr
  | _, .unary op k h a => unaryExpr op k h a.expr
  | _, .bitwise op k h l r => bitExpr op k h l.expr r.expr
  | _, .compare op k _ l r => comparisonExpr op k l.expr r.expr
  | _, .shift op k j h l r => shiftExpr op k j h l.expr r.expr
  | _, @IntegerTerm.cast _ _ dst (.fixed _) a => .cast a.expr (.integer dst.size dst.signed)
  | _, @IntegerTerm.cast _ _ dst .character a => .cast a.expr (.charToInt dst.size dst.signed)

def tree : {d : IntegerDecl} → IntegerTerm Γ d → IntTree
  | _, .literal k z _ => .intLit k z
  | _, .character c => .intLit u8 c.toNat
  | d, .temp ref => .intSlot d.kind ref.toNat
  | _, .cast dst a => .intCast dst a.tree
  | _, .ring op _ _ l r => .intRing op l.tree r.tree
  | _, .division op _ _ l r => .intDiv op l.tree r.tree
  | _, .unary op _ _ a => .intUnary op a.tree
  | _, .bitwise op _ _ l r => .intBit op l.tree r.tree
  | _, .compare op _ _ l r => .intCompare op l.tree r.tree
  | _, .shift op _ _ _ l r => .intShift op l.tree r.tree

theorem tree_kind (a : IntegerTerm Γ d) : integerKind a.tree = d.kind := by
  induction a with
  | literal | character | temp | cast | compare => rfl
  | ring op k h l r hl hr | division op k h l r hl hr | bitwise op k h l r hl hr =>
    simp only [tree, integerKind, hl, hr, IntegerDecl.kind, common_self h]
  | unary op k h a ha => simp only [tree, integerKind, ha, IntegerDecl.kind, h]
  | shift op k j h l r hl hr => simp only [tree, integerKind, hl, IntegerDecl.kind, h]

/-- Source judgments are indexed by the scoped term and mathematical value.
Temporary reads require a matching initialized declaration. -/
inductive Evaluates (env : IntegerBindings) : {d : IntegerDecl} → IntegerTerm Γ d → Int → Prop where
  | literal (k z fits) : Evaluates env (.literal k z fits) z
  | character (c : UInt8) : Evaluates env (.character c) c.toNat
  | temp {d : IntegerDecl} (ref : CVarRef Γ d.type) (init : env ref.toNat = some (d.kind, z))
      (fits : InRange d.kind z) : Evaluates env (.temp ref) z
  | cast (dst : IntKind) (h : Evaluates env a z) : Evaluates env (.cast dst a) (convertInt dst z)
  | ring (op : RingOp) {k : IntKind} (wide : promoteInt k = k)
      {l r : IntegerTerm Γ (.fixed k)} (left : Evaluates env l x) (right : Evaluates env r y)
      (defined : ringAt op k x y = some z) : Evaluates env (.ring op k wide l r) z
  | division (op : DivOp) {k : IntKind} (wide : promoteInt k = k)
      {l r : IntegerTerm Γ (.fixed k)} (left : Evaluates env l x) (right : Evaluates env r y)
      (safe : DivisionSafe k x y) : Evaluates env (.division op k wide l r) (divValue op x y)
  | unary (op : UnaryIntOp) {k : IntKind} (wide : promoteInt k = k)
      {a : IntegerTerm Γ (.fixed k)} (arg : Evaluates env a x) (defined : unaryAt op k x = some z) :
      Evaluates env (.unary op k wide a) z
  | bitwise (op : BitOp) {k : IntKind} (wide : promoteInt k = k)
      {l r : IntegerTerm Γ (.fixed k)} (left : Evaluates env l x) (right : Evaluates env r y) :
      Evaluates env (.bitwise op k wide l r) (bitAt op k x y)
  | compare (op : CmpOp) {k : IntKind} (wide : promoteInt k = k)
      {l r : IntegerTerm Γ (.fixed k)} (left : Evaluates env l x) (right : Evaluates env r y) :
      Evaluates env (.compare op k wide l r) (truthInt (compareValues op x y))
  | shift (op : ShiftOp) {k j : IntKind} (wide : promoteInt k = k)
      {l : IntegerTerm Γ (.fixed k)} {r : IntegerTerm Γ (.fixed j)}
      (left : Evaluates env l x) (right : Evaluates env r n) (defined : shiftAt op k x n = some z) :
      Evaluates env (.shift op k j wide l r) z

theorem Evaluates.range {a : IntegerTerm Γ d} (h : Evaluates env a z) : InRange d.kind z := by
  induction h with
  | literal _ _ fits | temp _ _ fits => exact fits
  | character c => exact character_range c
  | cast => apply convert_range
  | ring _ _ _ _ defined => exact finish_range defined
  | division op _ _ _ safe hx hy => exact division_range op hx hy safe
  | unary _ _ _ defined => exact unary_range defined
  | bitwise => exact convert_range _ _
  | compare => exact truthInt_range _
  | shift _ _ _ _ defined hx _ => exact shift_range hx defined

theorem Evaluates.correct {a : IntegerTerm Γ d} (h : Evaluates env a z) :
    intMeaning env a.tree = some z := by
  induction h with
  | literal k z fits => exact checkInt_some.mpr ⟨rfl, fits⟩
  | character c => exact checkInt_some.mpr ⟨rfl, character_range c⟩
  | temp ref init fits =>
    simp only [tree, intMeaning, init, Model.bind1, readDeclared_self]
    exact checkInt_some.mpr ⟨rfl, fits⟩
  | cast dst _ ih => simp [tree, intMeaning, ih, Model.bind1]
  | ring op wide left right defined hl hr =>
    simpa only [tree, intMeaning, tree_kind, IntegerDecl.kind, common_self wide, hl, hr, Model.bind2]
      using defined
  | division op wide left right safe hl hr =>
    have hx := left.range
    have hy := right.range
    simp only [IntegerDecl.kind] at hx hy
    simp only [tree, intMeaning, tree_kind, IntegerDecl.kind, common_self wide, hl, hr, Model.bind2,
      divisionAt, convert_preserves hx, convert_preserves hy]
    exact divideValues_safe op safe
  | unary op wide arg defined ha =>
    simpa only [tree, intMeaning, tree_kind, IntegerDecl.kind, wide, ha, Model.bind1] using defined
  | bitwise op wide left right hl hr =>
    simp only [tree, intMeaning, tree_kind, IntegerDecl.kind, common_self wide, hl, hr, Model.bind2]

  | compare op wide left right hl hr =>
    have hx := left.range
    have hy := right.range
    simp only [IntegerDecl.kind] at hx hy
    simp only [tree, intMeaning, tree_kind, IntegerDecl.kind, common_self wide, hl, hr,
      Model.bind2, compareAt, convert_preserves hx, convert_preserves hy]

  | shift op wide left right defined hl hr =>
    simpa only [tree, intMeaning, tree_kind, IntegerDecl.kind, wide, hl, hr, Model.bind2] using defined

end IntegerTerm

structure CheckedInteger (Γ : Type u) [CContext Γ] {Input : Type v}
    (env : Input → IntegerBindings) (d : IntegerDecl) (value : Input → Int) where
  term : IntegerTerm Γ d
  evaluates : ∀ x, term.Evaluates (env x) (value x)

namespace CheckedInteger
variable {Γ : Type u} [CContext Γ] {Input : Type v} {env : Input → IntegerBindings}

/-- Both kernels consume this exact ASCII word. The Rocq certificate's data
projection is the lowering of the tree identified here. -/
theorem word_correct (a : CheckedInteger Γ env d f) :
    decodeInt a.term.tree.word = some a.term.tree ∧ integerKind a.term.tree = d.kind ∧
    ∀ x, intWordValue (env x) a.term.tree.word = some (f x) := by
  refine ⟨decode_word _, a.term.tree_kind, fun x => ?_⟩
  rw [intWordValue, decode_word]
  exact (a.evaluates x).correct

def literal (k : IntKind) (z : Int) (fits : InRange k z := by decide) :
    CheckedInteger Γ env (.fixed k) (fun _ => z) :=
  ⟨.literal k z fits, fun _ => .literal k z fits⟩

def ofByte (c : UInt8) : CheckedInteger Γ env .character (fun _ => (c.toNat : Int)) :=
  ⟨.character c, fun _ => .character c⟩

/-- Check the supplied numeral before constructing a character byte. -/
def character (n : Nat) (fits : n < 256 := by decide) :
    CheckedInteger Γ env .character (fun _ => (n : Int)) :=
  ofByte (UInt8.ofNatLT n fits)

def temp (d : IntegerDecl) (ref : CVarRef Γ d.type) (init : ∀ x, env x ref.toNat = some (d.kind, f x))
    (fits : ∀ x, InRange d.kind (f x)) : CheckedInteger Γ env d f :=
  ⟨.temp ref, fun x => .temp ref (init x) (fits x)⟩

def cast (dst : IntKind) (a : CheckedInteger Γ env d f) :
    CheckedInteger Γ env (.fixed dst) (fun x => convertInt dst (f x)) :=
  ⟨.cast dst a.term, fun x => .cast dst (a.evaluates x)⟩

def promote (a : CheckedInteger Γ env d f) : CheckedInteger Γ env (.fixed (promoteInt d.kind)) f :=
  ⟨.cast _ a.term, fun x => by
    have h := a.evaluates x
    simpa only [promotion_value h.range] using h.cast (promoteInt d.kind)⟩

/-- Both operands of a usual arithmetic conversion receive the same Clight
type, including a signed 64-bit operand paired with an unsigned 32-bit one. -/
def common (a : CheckedInteger Γ env l f) (b : CheckedInteger Γ env r g) :=
  let k := commonInt l.kind r.kind
  (a.cast k, b.cast k)

/-- Signed operators require their exact mathematical result to fit. Unsigned
operators always reduce that result at the common arithmetic width. -/
def arithmeticResult (k : IntKind) (z : Int) := if k.signed then z else convertInt k z

private theorem finish_result (k : IntKind) (z : Int) (safe : k.signed = true → InRange k z) :
    finishInt k z = some (arithmeticResult k z) := by
  cases k <;> first | rfl | exact checkInt_some.mpr ⟨rfl, safe rfl⟩

def mathResult (op : RingOp) (k : IntKind) (x y : Int) :=
  ringValue op (convertInt k x) (convertInt k y)

def ring (op : RingOp) (a : CheckedInteger Γ env l f) (b : CheckedInteger Γ env r g)
    (safe : ∀ x, (commonInt l.kind r.kind).signed = true →
      InRange (commonInt l.kind r.kind) (mathResult op (commonInt l.kind r.kind) (f x) (g x))
      := by intros; first | contradiction | decide) :
    CheckedInteger Γ env (.fixed (commonInt l.kind r.kind)) (fun x =>
      arithmeticResult (commonInt l.kind r.kind) (mathResult op (commonInt l.kind r.kind) (f x) (g x))) := by
  let k := commonInt l.kind r.kind
  let wide := common_promoted l.kind r.kind
  refine ⟨.ring op k wide (a.cast k).term (b.cast k).term, fun x => ?_⟩
  apply IntegerTerm.Evaluates.ring op wide ((a.cast k).evaluates x) ((b.cast k).evaluates x)
  change ringAt op k (convertInt k (f x)) (convertInt k (g x)) = _
  simp only [ringAt, convert_idem]
  exact finish_result k _ (safe x)

/-- Restrict the input family without changing the declaration, operand or value. -/
def atInputs {J : Type w} (a : CheckedInteger Γ env d f) (inputs : J → Input) :
    CheckedInteger Γ (fun j => env (inputs j)) d (fun j => f (inputs j)) :=
  ⟨a.term,fun j => a.evaluates (inputs j)⟩

/-- Division when both operands already have the promoted type. The domain
may be restricted by a surrounding guard. No additional cast is needed. -/
def dividePromoted {k : IntKind} (op : DivOp) (a : CheckedInteger Γ env (.fixed k) f)
    (b : CheckedInteger Γ env (.fixed k) g)
    (safe : ∀ i, DivisionSafe k (f i) (g i))
    (wide : promoteInt k = k := by rfl) :
    CheckedInteger Γ env (.fixed k) (fun i => divValue op (f i) (g i)) :=
  ⟨.division op k wide a.term b.term,
    fun i => .division op wide (a.evaluates i) (b.evaluates i) (safe i)⟩

/-- Division and remainder truncate toward zero. Clients discharge the domain
condition on the converted operands for every input. -/
def division (op : DivOp) (a : CheckedInteger Γ env l f) (b : CheckedInteger Γ env r g)
    (safe : ∀ x, let k := commonInt l.kind r.kind
      DivisionSafe k (convertInt k (f x)) (convertInt k (g x)) := by intro; decide) :
    CheckedInteger Γ env (.fixed (commonInt l.kind r.kind)) (fun x =>
      let k := commonInt l.kind r.kind
      divValue op (convertInt k (f x)) (convertInt k (g x))) := by
  let k := commonInt l.kind r.kind
  exact dividePromoted op (a.cast k) (b.cast k) safe (common_promoted _ _)

def bitwise (op : BitOp) (a : CheckedInteger Γ env l f) (b : CheckedInteger Γ env r g) :
    CheckedInteger Γ env (.fixed (commonInt l.kind r.kind)) (fun x =>
      let k := commonInt l.kind r.kind
      bitAt op k (convertInt k (f x)) (convertInt k (g x))) := by
  let k := commonInt l.kind r.kind
  let wide := common_promoted l.kind r.kind
  exact ⟨.bitwise op k wide (a.cast k).term (b.cast k).term,
    fun x => .bitwise op wide ((a.cast k).evaluates x) ((b.cast k).evaluates x)⟩

def unaryValue (op : UnaryIntOp) (k : IntKind) (v : Int) : Int :=
  match op with
  | .opposite => arithmeticResult k (-v)
  | .complement => convertInt k (complementValue v)
  | .logicalNot => truthInt (decide (v = 0))

/-- Complement and logical negation are total. Arithmetic negation only needs
a bound on a signed promoted result. -/
def unary (op : UnaryIntOp) (a : CheckedInteger Γ env d f)
    (safe : op = .opposite → (promoteInt d.kind).signed = true →
      ∀ x, InRange (promoteInt d.kind) (-(f x)) := by intros; first | contradiction | decide) :
    CheckedInteger Γ env (.fixed (unaryResultKind op (promoteInt d.kind)))
      (fun x => unaryValue op (promoteInt d.kind) (f x)) := by
  let k := promoteInt d.kind
  have wide : promoteInt k = k := promote_idem d.kind
  refine ⟨.unary op k wide a.promote.term, fun x => .unary op wide (a.promote.evaluates x) ?_⟩
  cases op with
  | opposite => exact finish_result k _ (fun signed => safe rfl signed x)
  | complement | logicalNot => rfl

def compare (op : CmpOp) (a : CheckedInteger Γ env l f) (b : CheckedInteger Γ env r g) :
    CheckedInteger Γ env (.fixed s32) (fun x => compareAt op (commonInt l.kind r.kind) (f x) (g x)) := by
  let k := commonInt l.kind r.kind
  let wide := common_promoted l.kind r.kind
  exact ⟨.compare op k wide (a.cast k).term (b.cast k).term,
    fun x => .compare op wide ((a.cast k).evaluates x) ((b.cast k).evaluates x)⟩

/-- Count bounds use the promoted left width. Left shift additionally requires
a nonnegative operand and a representable signed product. -/
def ShiftSafe (op : ShiftOp) (k : IntKind) (x n : Int) : Prop :=
  (0 ≤ n ∧ n < width k) ∧ (op = .shiftLeft → 0 ≤ x ∧ (k.signed = true → InRange k (x * shiftScale n)))

instance (op k x n) : Decidable (ShiftSafe op k x n) :=
  inferInstanceAs (Decidable ((_ ∧ _) ∧ (_ → _ ∧ (_ → _))))

def shiftValue (op : ShiftOp) (k : IntKind) (x n : Int) : Int :=
  match op with
  | .shiftLeft => arithmeticResult k (x * shiftScale n)
  | .shiftRight => x / shiftScale n

def shift (op : ShiftOp) (a : CheckedInteger Γ env l f) (b : CheckedInteger Γ env r g)
    (safe : ∀ x, ShiftSafe op (promoteInt l.kind) (f x) (g x) := by intro; decide) :
    CheckedInteger Γ env (.fixed (promoteInt l.kind)) (fun x => shiftValue op (promoteInt l.kind) (f x) (g x)) := by
  let k := promoteInt l.kind
  have wide : promoteInt k = k := promote_idem l.kind
  refine ⟨.shift op k _ wide a.promote.term b.promote.term, fun x =>
    .shift op wide (a.promote.evaluates x) (b.promote.evaluates x) ?_⟩
  obtain ⟨count, domain⟩ := safe x
  rw [shiftAt, countOK_true.mpr count]
  cases op with
  | shiftLeft =>
    obtain ⟨nonneg, fits⟩ := domain rfl
    change (if decide (0 ≤ f x) then finishInt k (f x * shiftScale (g x)) else none) = _
    rw [ite_eq_left (decide_eq_true nonneg)]
    exact finish_result k _ fits
  | shiftRight =>
    exact congrArg some (Int.fdiv_eq_ediv_of_nonneg (f x) (Int.le_of_lt (scale_pos (g x))))

end CheckedInteger
end LeanC.Clight
