import LeanC.Clight.IntegerModel

namespace LeanC.Clight
open IntegerModel BinaryFloatFormat IntTree
open Model (bind1)

namespace FloatModel
open IntKind
private abbrev sameN (a b : Nat) := decide (a = b)
private abbrev None {α} := @Option.none α

def floatBitsKind (fmt : BinaryFloatFormat) : IntKind := float_shared% "floatBitsKind"
def readFloatBits (fmt : BinaryFloatFormat) (t : IntTree) : Option Int := float_shared% "readFloatBits"
def floatLiteralBits (fmt : BinaryFloatFormat) (w : String) : Option Int := float_shared% "floatLiteralBits"
/-- Observe the exact source format and bits carried by a raw literal node. -/
def sourceBits? {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] :
    CExpr Γ α → Option (BinaryFloatFormat × Int)
  | .lit (.floatBits fmt bits _) _ => some (fmt, bits.toNat)
  | _ => none
end FloatModel

/-- Every IEEE bit pattern is a literal, including signed zeros and all NaN payloads. -/
structure FloatLiteral (fmt : BinaryFloatFormat) where
  bits : BitVec fmt.width

namespace FloatLiteral
open FloatModel
variable {fmt : BinaryFloatFormat}

def expr (a : FloatLiteral fmt) (Γ : Type u) [CContext Γ] : CExpr Γ (CFloatType fmt.size) :=
  .lit (.floatBits fmt a.bits rfl) rfl

def word (a : FloatLiteral fmt) : String :=
  (intLit (floatBitsKind fmt) a.bits.toNat).word

theorem word_correct (a : FloatLiteral fmt) :
    a.word.toList.all (fun c => decide (c.toNat < 128)) = true ∧
    floatLiteralBits fmt a.word = some (Int.ofNat a.bits.toNat) := by
  refine ⟨IntTree.word_ascii _, ?_⟩
  rw [word, floatLiteralBits, IntegerModel.decode_word]
  change (if decide (kindNumber _ = kindNumber _) then checkInt _ _ else none) = _
  rw [if_pos (decide_eq_true rfl), checkInt_some]
  refine ⟨rfl, ?_⟩
  cases fmt <;> exact ⟨Int.natCast_nonneg _, Int.ofNat_lt.mpr a.bits.isLt⟩

theorem expr_word_correct (a : FloatLiteral fmt) (Γ : Type u) [CContext Γ] :
    sourceBits? (a.expr Γ) = (floatLiteralBits fmt a.word).map (fmt, ·) := by
  rw [a.word_correct.2]
  rfl

end FloatLiteral
end LeanC.Clight
