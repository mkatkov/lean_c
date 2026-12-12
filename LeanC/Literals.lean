import LeanC.Types
import LeanC.TypeClasses
import LeanC.Arrays
import LeanC.Context

/-!
# Literals — intrinsically typed C literals (T1)

`CLiteral α` carries its draft C type as an index. `CExpr.lit` checks
`litFitsType`. Direct serialization with `emitLit` takes the literal alone.
Target typing, escaping, encoded storage and table-element validation are
tracked in `doc/expression_hardening.md`.

An integer table carries its width, signedness, length and values. Its
expression check requires a positive length and verifies each element.

Costs (if any) are assigned per resource type via `CContext.setResource`
+ `CResource` instances in the caller's file — no hardwired bounds here.
-/

namespace LeanC

/-- Storage of a narrow string on the UTF-8 execution target, including its trailing zero. -/
def stringExtent (s : String) : Nat := s.utf8ByteSize + 1

/-- The initializer preserves embedded zero bytes. -/
def stringBytes (s : String) : List UInt8 := s.toUTF8.data.toList ++ [0]

theorem stringBytes_length (s : String) : (stringBytes s).length = stringExtent s := by
  simp only [stringBytes, stringExtent, List.length_append, Array.length_toList, List.length_cons, List.length_nil]
  rfl

/-- Intrinsically typed C literal. Equality proofs are trailing `α = …` args
so `rfl` discharges them at use sites.
NOTE (universe): `α : Type` (i.e. `Type 0`), not `Type u` — the scalar and static-block
indices used here live in `Type 0`. -/
inductive CLiteral (α : Type) [IsCType α] where
| intLit   : (sz : CIntSize) → (sgn : Bool) → (v : Int) → α = CIntType sz sgn → CLiteral α
| charLit  : (v : UInt8) → α = CCharType Unit → CLiteral α
| floatLit : (sz : CFloatSize) → (v : Float) → α = CFloatType sz → CLiteral α
| floatBits : (fmt : BinaryFloatFormat) → BitVec fmt.width → α = CFloatType fmt.size → CLiteral α
| strLit   : (s : String) → α = CGlobalStaticMemoryBlock (CCharType Unit) (stringExtent s) → CLiteral α
| tableLit : (sz : CIntSize) → (signed : Bool) → (n : Nat) → (elems : Vector Int n)
    → α = CGlobalStaticMemoryBlock (CIntType sz signed) n → CLiteral α

/-- Range bounds for `intLit` (`lo, hi` inclusive). -/
def intMinMax : CIntSize → Bool → Int × Int
| .I8, true => (-128, 127)
| .I8, false => (0, 255)
| .I16, true => (-32768, 32767)
| .I16, false => (0, 65535)
| .I32, true => (-2147483648, 2147483647)
| .I32, false => (0, 4294967295)
| .I64, true => (-9223372036854775808, 9223372036854775807)
| .I64, false => (0, 18446744073709551615)

def intFits (sz : CIntSize) (signed : Bool) (v : Int) : Bool :=
  let (lo, hi) := intMinMax sz signed
  decide (lo ≤ v ∧ v ≤ hi)

/-- Integer literals and nonempty integer tables are checked at their declared width. -/
def litFitsType {α} [IsCType α] : CLiteral α → Bool
| .intLit sz signed v _ => intFits sz signed v
| .charLit _ _ | .floatLit _ _ _ | .floatBits _ _ _ | .strLit _ _ => true
| .tableLit sz signed n elems _ => n != 0 && elems.toList.all (intFits sz signed)

/-- `intLit` example: 42 fits in signed I32. -/
example : litFitsType (α := CIntType .I32 true) (.intLit .I32 true 42 rfl) = true := by
  decide

end LeanC
