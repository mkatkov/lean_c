import LeanC.Clight.Shared
import LeanC.Clight.Integer

namespace LeanC.Clight
open IntegerModel BinaryFloatFormat

namespace FloatModel
open LeanC.Clight.Model (zmod floorDiv)
open Model (bind1)
open List
private abbrev zsub (a b : Int) := a - b
private abbrev zadd (a b : Int) := a + b
private abbrev zmul (a b : Int) := a * b
private abbrev sameZ (a b : Int) := decide (a = b)
private abbrev lessZ (a b : Int) := decide (a < b)
private abbrev leZ (a b : Int) := decide (a ≤ b)
private abbrev magnitudeLog (z : Int) : Int := z.natAbs.log2
private abbrev Some {α} := @Option.some α
private abbrev None {α} := @Option.none α

def floatPrecision (fmt : BinaryFloatFormat) : Int := float_shared% "floatPrecision"
def spacingExponent (fmt : BinaryFloatFormat) (z : Int) : Int := float_shared% "spacingExponent"
def nearestQuotient (q r d : Int) : Int := float_shared% "nearestQuotient"
def roundMultiple (z d : Int) : Int := float_shared% "roundMultiple"
/-- Exact mathematical value of converting a machine integer with round-to-nearest, ties-to-even. -/
def roundInteger (fmt : BinaryFloatFormat) (z : Int) : Int := float_shared% "roundInteger"

/-- Evaluate rounding from bounds on the magnitude, including immediately below a power of two. -/
theorem roundInteger_of_binade (fmt : BinaryFloatFormat) {z : Int} (e : Nat)
    (lo : 2 ^ e ≤ z.natAbs) (hi : z.natAbs < 2 ^ (e + 1)) :
    let exponent := (e : Int) + 1 - floatPrecision fmt
    roundInteger fmt z = if exponent ≤ 0 then z else roundMultiple z (shiftScale exponent) := by
  have nz : z.natAbs ≠ 0 := Nat.ne_of_gt (Nat.lt_of_lt_of_le (Nat.pow_pos (by decide)) lo)
  have l := (Nat.le_log2 nz).mpr lo
  have h := (Nat.log2_lt nz).mpr hi
  have lg : z.natAbs.log2 = e := by omega
  simp [roundInteger, spacingExponent, magnitudeLog, lg, leZ, zsub, zadd]

inductive FloatTree where
  | floatBitsNode (fmt : BinaryFloatFormat) (bits : Int)
  | floatIntNode (fmt : BinaryFloatFormat) (operand : IntTree)

inductive FloatObservation where
  | bitPattern (bits : Int)
  | roundedValue (integer : Int) (negative : Bool)
  deriving DecidableEq
open FloatTree FloatObservation

def floatKind (t : FloatTree) : BinaryFloatFormat := float_shared% "floatKind"
def integerObservation (fmt : BinaryFloatFormat) (z : Int) : FloatObservation :=
  float_shared% "integerObservation"
def floatMeaning (lookup : IntegerBindings) (t : FloatTree) : Option FloatObservation :=
  float_shared% "floatMeaning"

private abbrev letters := String.toList
private abbrev byteCode := Char.toNat
private abbrev fromLetters := String.ofList

def readFloatNode (c : Nat) (t : IntTree) : Option FloatTree := float_shared% "readFloatNode"
def decodeFloat (w : String) : Option FloatTree := float_shared% "decodeFloat"
def floatWordValue (lookup : IntegerBindings) (w : String) : Option FloatObservation :=
  float_shared% "floatWordValue"
end FloatModel

open FloatModel

/-- Both syntax projections preserve the integer operand and the destination format. -/
inductive FloatTerm (Γ : Type u) [CContext Γ] : BinaryFloatFormat → Type (u+1) where
  | literal {fmt} (a : FloatLiteral fmt) : FloatTerm Γ fmt
  | fromInteger (fmt : BinaryFloatFormat) {d} (a : IntegerTerm Γ d) : FloatTerm Γ fmt

namespace FloatTerm
variable {Γ : Type u} [CContext Γ]

def castWitness : (d : IntegerDecl) → (fmt : BinaryFloatFormat) → ValidCast d.type (CFloatType fmt.size)
  | .fixed .s32, .binary32 => .toFloat32
  | .fixed _, fmt => .integerToFloat fmt
  | .character, fmt => .charToFloat fmt

def expr : {fmt : BinaryFloatFormat} → FloatTerm Γ fmt → CExpr Γ (CFloatType fmt.size)
  | _, .literal a => a.expr Γ
  | _, .fromInteger fmt a => .cast a.expr (castWitness _ fmt)

def tree : {fmt : BinaryFloatFormat} → FloatTerm Γ fmt → FloatTree
  | fmt, .literal a => .floatBitsNode fmt a.bits.toNat
  | _, .fromInteger fmt a => .floatIntNode fmt a.tree

def word : {fmt : BinaryFloatFormat} → FloatTerm Γ fmt → String
  | fmt, .literal a => String.ofList ((match fmt with | .binary32 => 'f' | .binary64 => 'd') :: a.word.toList)
  | _, .fromInteger fmt a => String.ofList ((match fmt with | .binary32 => 'F' | .binary64 => 'D') :: a.tree.word.toList)

theorem word_ascii (t : FloatTerm Γ fmt) : t.word.toList.all (fun c => decide (c.toNat < 128)) = true := by
  cases t with
  | literal a => cases fmt <;> rw [word, String.toList_ofList] <;> exact a.word_correct.1
  | fromInteger a => cases fmt <;> rw [word, String.toList_ofList] <;> exact a.tree.word_ascii

theorem word_decodes (t : FloatTerm Γ fmt) : decodeFloat t.word = some t.tree := by
  cases t with
  | literal a =>
    have h := a.word_correct.2
    unfold floatLiteralBits FloatLiteral.word at h
    rw [IntegerModel.decode_word] at h
    simp only [Model.bind1] at h
    simp only [decodeFloat, word, FloatModel.letters, fromLetters, String.toList_ofList, String.ofList_toList]
    cases fmt <;> change (Model.bind1 _ (decodeInt (IntTree.intLit _ _).word)) = _ <;> rw [IntegerModel.decode_word]
    all_goals
      change (Model.bind1 _ (readFloatBits _ _)) = _
      rw [h]; rfl
  | fromInteger a =>
    simp only [decodeFloat, word, FloatModel.letters, fromLetters, String.toList_ofList, String.ofList_toList]
    cases fmt <;> change (Model.bind1 _ (decodeInt a.tree.word)) = _ <;> rw [IntegerModel.decode_word] <;> rfl

inductive Evaluates (env : IntegerBindings) : {fmt : BinaryFloatFormat} → FloatTerm Γ fmt → FloatObservation → Prop
  | literal {fmt} (a : FloatLiteral fmt) : Evaluates env (.literal a) (.bitPattern a.bits.toNat)
  | fromInteger (fmt) {d} {a : IntegerTerm Γ d} {z} (arg : a.Evaluates env z) :
      Evaluates env (.fromInteger fmt a) (integerObservation fmt z)

theorem Evaluates.correct {t : FloatTerm Γ fmt} (h : Evaluates env t v) : floatMeaning env t.tree = some v := by
  cases h with
  | literal a =>
    change (Model.bind1 _ (checkInt _ _)) = _
    have bound := a.bits.isLt
    rw [checkInt_some.mpr ⟨rfl, by cases fmt <;> exact ⟨Int.natCast_nonneg _, Int.ofNat_lt.mpr bound⟩⟩]
    rfl
  | fromInteger arg => change (Model.bind1 _ (intMeaning _ _)) = _; rw [arg.correct]; rfl

end FloatTerm

structure CheckedFloat (Γ : Type u) [CContext Γ] {Input : Type v} (env : Input → IntegerBindings)
    (fmt : BinaryFloatFormat) (value : Input → FloatObservation) where
  term : FloatTerm Γ fmt
  evaluates : ∀ x, term.Evaluates (env x) (value x)

variable {Γ : Type u} [CContext Γ] {Input : Type v} {env : Input → IntegerBindings}

def FloatLiteral.checked (a : FloatLiteral fmt) : CheckedFloat Γ env fmt (fun _ => .bitPattern a.bits.toNat) :=
  ⟨.literal a, fun _ => .literal a⟩

def CheckedInteger.toFloat (fmt : BinaryFloatFormat) (a : CheckedInteger Γ env d f) :
    CheckedFloat Γ env fmt (fun x => integerObservation fmt (f x)) :=
  ⟨.fromInteger fmt a.term, fun x => .fromInteger fmt (a.evaluates x)⟩

theorem CheckedFloat.word_correct (a : CheckedFloat Γ env fmt f) :
    decodeFloat a.term.word = some a.term.tree ∧ floatKind a.term.tree = fmt ∧
    ∀ x, floatWordValue (env x) a.term.word = some (f x) := by
  refine ⟨a.term.word_decodes, by cases a.term <;> rfl, fun x => ?_⟩
  rw [floatWordValue, a.term.word_decodes]
  exact (a.evaluates x).correct

end LeanC.Clight
