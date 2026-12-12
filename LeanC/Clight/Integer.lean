import LeanC.Clight.IntegerModel

namespace LeanC.Clight
open IntegerModel IntegerModel.IntKind

def IntegerModel.IntKind.size : IntKind → CIntSize
  | s8 | u8 => .I8 | s16 | u16 => .I16 | s32 | u32 => .I32 | s64 | u64 => .I64

def IntegerModel.IntKind.signed : IntKind → Bool
  | s8 | s16 | s32 | s64 => true | _ => false

/-- The source distinguishes a character from a fixed-width integer. Clight
uses the unsigned byte representation for plain char on this target. -/
inductive IntegerDecl where
  | fixed (k : IntKind)
  | character

def IntegerDecl.kind : IntegerDecl → IntKind
  | .fixed k => k | .character => u8

def IntegerDecl.type : IntegerDecl → Type
  | .fixed k => CIntType k.size k.signed | .character => CCharType Unit

instance (d : IntegerDecl) : IsCType d.type := by cases d <;> unfold IntegerDecl.type <;> infer_instance

theorem integer_literal_range (k : IntKind) (z : Int) :
    intFits k.size k.signed z = true ↔ InRange k z := by
  have bounds : intMinMax k.size k.signed = (lowerBound k, lowerBound k + span k - 1) := by
    cases k <;> rfl
  simp [intFits, bounds, InRange]
  omega

abbrev IntegerBindings := Nat → Option (IntKind × Int)

/-- A scoped term has one source expression and one lowering tree. Every
constructor determines both, even for an empty family of inputs. -/
inductive IntegerTerm (Γ : Type u) [CContext Γ] : IntegerDecl → Type (u+1) where
  | literal (k : IntKind) (z : Int) (fits : InRange k z) : IntegerTerm Γ (.fixed k)
  | character (c : UInt8) : IntegerTerm Γ .character
  | temp {d : IntegerDecl} (ref : CVarRef Γ d.type) : IntegerTerm Γ d
  | cast (dst : IntKind) {src} (a : IntegerTerm Γ src) : IntegerTerm Γ (.fixed dst)

namespace IntegerTerm
variable {Γ : Type u} [CContext Γ]

def expr : {d : IntegerDecl} → IntegerTerm Γ d → CExpr Γ d.type
  | _, .literal k z fits => .lit (.intLit k.size k.signed z rfl) ((integer_literal_range k z).mpr fits)
  | _, .character c => .lit (.charLit c rfl) rfl
  | _, .temp ref => .var ref
  | _, @IntegerTerm.cast _ _ dst (.fixed _) a => .cast a.expr (.integer dst.size dst.signed)
  | _, @IntegerTerm.cast _ _ dst .character a => .cast a.expr (.charToInt dst.size dst.signed)

def tree : {d : IntegerDecl} → IntegerTerm Γ d → IntTree
  | _, .literal k z _ => .intLit k z
  | _, .character c => .intLit u8 c.toNat
  | d, .temp ref => .intSlot d.kind ref.toNat
  | _, .cast dst a => .intCast dst a.tree

theorem tree_kind (a : IntegerTerm Γ d) : integerKind a.tree = d.kind := by cases a <;> rfl

/-- Source judgments are indexed by the scoped term and mathematical value.
Temporary reads require a matching initialized declaration. -/
inductive Evaluates (env : IntegerBindings) : {d : IntegerDecl} → IntegerTerm Γ d → Int → Prop where
  | literal (k z fits) : Evaluates env (.literal k z fits) z
  | character (c : UInt8) : Evaluates env (.character c) c.toNat
  | temp {d : IntegerDecl} (ref : CVarRef Γ d.type) (init : env ref.toNat = some (d.kind, z))
      (fits : InRange d.kind z) : Evaluates env (.temp ref) z
  | cast (dst : IntKind) (h : Evaluates env a z) : Evaluates env (.cast dst a) (convertInt dst z)

theorem Evaluates.correct {a : IntegerTerm Γ d} (h : Evaluates env a z) :
    intMeaning env a.tree = some z := by
  induction h with
  | literal k z fits => exact checkInt_some.mpr ⟨rfl, fits⟩
  | character c =>
    apply checkInt_some.mpr
    have byte := c.toFin.isLt
    change c.toNat < 256 at byte
    change _ = _ ∧ 0 ≤ (c.toNat : Int) ∧ (c.toNat : Int) < 0 + 256
    omega
  | temp ref init fits =>
    simp only [tree, intMeaning, init, Model.bind1, readDeclared_self]
    exact checkInt_some.mpr ⟨rfl, fits⟩
  | cast dst _ ih => simp [tree, intMeaning, ih, Model.bind1]

theorem Evaluates.range {a : IntegerTerm Γ d} (h : Evaluates env a z) : InRange d.kind z := by
  cases h with
  | literal _ _ fits | temp _ _ fits => exact fits
  | character c =>
    have byte := c.toFin.isLt
    change c.toNat < 256 at byte
    change 0 ≤ (c.toNat : Int) ∧ (c.toNat : Int) < 0 + 256
    omega
  | cast => apply convert_range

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

end CheckedInteger
end LeanC.Clight
