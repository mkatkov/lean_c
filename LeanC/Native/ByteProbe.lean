import LeanC.Native.CopyLoop
import LeanC.Native.PointerRead

namespace LeanC.Native.Scan
open LeanC.Native.Aggregate LeanC.Native.Heap
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-!
Byte search consumes three expressions with independent exact-value
proofs. The selected offset is relative to the caller's actual base.
The load premise is needed for comparison, and can come from any
compatible caller memory. A cast to a byte pointer alone does not
establish readability.
-/

variable {ge : genv} {e : env} {le : temp_env} {m : mem}
    {base cursor needle : expr} {start i : Nat} {b : block} {x c : Int}

def byteAddress (base cursor : expr) : expr :=
  addCode Copy.byte (.Ecast base (ptrType Copy.byte)) cursor

def hit (base cursor : expr) : expr := .Ecast (byteAddress base cursor) voidPtr
def nullPtr : expr := .Ecast (integerLiteral .u64 0) voidPtr

theorem null_exact : ExactValue ge e le m nullPtr Vnullptr :=
  cast_exact _ (integerLiteral_exact .u64 0) rfl

theorem address_exact
    (baseTy : typeof base = voidPtr) (cursorTy : typeof cursor = intType .u64)
    (baseValue : ExactValue ge e le m base (.Vptr b (sizeWord start)))
    (cursorValue : ExactValue ge e le m cursor (intValue .u64 i))
    (fits : start + i ≤ 18446744073709551615) :
    ExactValue ge e le m (byteAddress base cursor) (ptrValue Copy.byte b (start+i)) := by
  have raw : ExactValue ge e le m (.Ecast base (ptrType Copy.byte)) (ptrValue Copy.byte b start) := by
    rw [ptrValue,show offset Copy.byte start = start from Nat.mul_one _]
    exact cast_exact _ baseValue (by rw [baseTy]; rfl)
  have ix : InRange .u64 i := by change 0 ≤ _ ∧ _ < 18446744073709551616; omega
  exact shift_exact raw rfl cursorValue cursorTy ix (by omega)

theorem hit_exact
    (baseTy : typeof base = voidPtr) (cursorTy : typeof cursor = intType .u64)
    (baseValue : ExactValue ge e le m base (.Vptr b (sizeWord start)))
    (cursorValue : ExactValue ge e le m cursor (intValue .u64 i))
    (fits : start + i ≤ 18446744073709551615) :
    ExactValue ge e le m (hit base cursor) (ptrValue Copy.byte b (start+i)) :=
  cast_exact _ (address_exact baseTy cursorTy baseValue cursorValue fits) rfl

/-- A scalar byte read is justified independently of its consumer. -/
theorem load_byte {p : expr} {j : Nat}
    (addr : ExactValue ge e le m p (ptrValue Copy.byte b j))
    (loaded : Mem.loadv .Mint8unsigned m (ptrValue Copy.byte b j) =
      some (scalarDatum Copy.byte.kind x)) :
    ExactValue ge e le m (Pointer.loadCode Copy.byte p) (intValue .u8 x) := by
  intro v
  erw [read_iff Copy.byte addr]
  change Mem.loadv .Mint8unsigned m (ptrValue Copy.byte b j) = some v ↔ _
  rw [loaded, Option.some.injEq]
  exact eq_comm

/-- Both byte operands undergo ordinary integer promotion. -/
def compareBytes (op : CmpOp) (left right : expr) : expr :=
  .Ebinop (compareOp op) (intCastCode .s32 left) (intCastCode .s32 right) (intType .s32)

def probe (base cursor needle : expr) : expr :=
  compareBytes .equalTo (Pointer.loadCode Copy.byte (byteAddress base cursor)) (intCastCode .u8 needle)

theorem promote_byte {a : expr} (ty : typeof a = intType .u8)
    (v : ExactValue ge e le m a (intValue .u8 x)) (range : InRange .u8 x) :
    ExactValue ge e le m (intCastCode .s32 a) (intValue .s32 x) := by
  have cast := int_cast .u8 .s32 range m
  rw [← ty,show convertInt .s32 x = x from promotion_value range] at cast
  exact cast_exact _ v cast

theorem compareBytes_exact (op : CmpOp) {left right : expr} {y : Int}
    (lt : typeof left = intType .u8) (rt : typeof right = intType .u8)
    (a : ExactValue ge e le m left (intValue .u8 x))
    (b : ExactValue ge e le m right (intValue .u8 y))
    (hx : InRange .u8 x) (hy : InRange .u8 y) :
    ExactValue ge e le m (compareBytes op left right) (intValue .s32 (truthInt (compareValues op x y))) := by
  have wide {z : Int} (hz : InRange .u8 z) : InRange .s32 z := by
    rw [← (show convertInt .s32 z = z from promotion_value hz)]
    exact convert_range _ _
  exact binary_exact _ (promote_byte lt a hx) (promote_byte rt b hy)
    (comparison_correct ge.genv_cenv m op rfl (wide hx) (wide hy))

theorem probe_exact
    (baseTy : typeof base = voidPtr) (cursorTy : typeof cursor = intType .u64)
    (baseValue : ExactValue ge e le m base (.Vptr b (sizeWord start)))
    (cursorValue : ExactValue ge e le m cursor (intValue .u64 i))
    (fits : start + i ≤ 18446744073709551615)
    (needleTy : typeof needle = intType .s32)
    (needleValue : ExactValue ge e le m needle (intValue .s32 c))
    (arg : InRange .s32 c) (range : InRange .u8 x)
    (loaded : Mem.loadv .Mint8unsigned m (ptrValue Copy.byte b (start+i)) =
      some (scalarDatum Copy.byte.kind x)) :
    ExactValue ge e le m (probe base cursor needle)
      (intValue .s32 (truthInt (decide (x = convertInt .u8 c)))) := by
  have addr := address_exact baseTy cursorTy baseValue cursorValue fits
  have right : ExactValue ge e le m (intCastCode .u8 needle) (intValue .u8 (convertInt .u8 c)) :=
    cast_exact _ needleValue (by rw [needleTy]; exact int_cast .s32 .u8 arg m)
  exact compareBytes_exact .equalTo rfl rfl (load_byte addr loaded) right range (convert_range .u8 c)

end LeanC.Native.Scan
