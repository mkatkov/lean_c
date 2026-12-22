import Tests.TestLibcLocals
import Tests.TestLibcFiles

/-!
Can the same source slices still justify both probes when the recovered
cursor is an addressable local? An active frame preserves the original heap
and the initialized bindings supply operand values in the current memory.
-/
namespace Tests.LibcRecoveredProbe
open LeanC LeanC.BoundedScan LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.Native LeanC.Native.Heap LeanC.Native.Aggregate LeanC.Native.Parameters
open Tests.LibcLocals LeanC.LibcScan LeanC.LibcDifference
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def search := Scan.probe (localPlace LibcFunction.baseId voidPtr)
  (localPlace LibcFunction.cursorId (intType .u64)) (localPlace LibcFunction.needleId (intType .s32))

def found := Scan.hit (localPlace LibcFunction.baseId voidPtr)
  (localPlace LibcFunction.cursorId (intType .u64))

variable {n start off : Nat} {h : CHeap scalarTarget} {count count' c : Int}
    {ge : genv} {e : env} {initial m : mem} {ids : Blocks} {decls : List (ident × Ctypes.type)}

theorem search_exact (ref : CDynamicMemoryBlock h ⟨byte,count⟩) (xs : Bytes n)
    (fits : start + n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i)) (arg : InRange .s32 c)
    (world : Realizes h ids initial) (agree : Agrees h (LibcBuffer.contents ref xs start) ids initial)
    (active : Active ge decls initial e m)
    (base : Resident e m (.address LibcFunction.baseId .Tvoid (ids ref.id) (sizeWord start)))
    (needle : Resident e m (.mk LibcFunction.needleId (.integer (.fixed .s32)) c arg))
    (i : Fin n) (le : temp_env)
    (cursor : ExactValue ge e le m (localPlace LibcFunction.cursorId (intType .u64))
      (intValue .u64 i.val)) :
    ExactValue ge e le m search (intValue .s32 (truthInt (matchByte xs c i).isSome)) ∧
    ExactValue ge e le m found (ptrValue byte (ids ref.id) (start+i.val)) := by
  have cap := LibcLimits.extent_bound ref fits
  have read := LibcBuffer.load ref xs fits (world.unchanged active.preserves)
    (agree.unchanged active.preserves) i
  have ptr : ExactValue ge e le m (localPlace LibcFunction.baseId voidPtr)
      (.Vptr (ids ref.id) (sizeWord start)) := base.read ge le
  have cmp : ExactValue ge e le m search
      (intValue .s32 (truthInt (decide (xs i = convertInt .u8 c)))) :=
    Scan.probe_exact rfl rfl ptr cursor (by omega) rfl (needle.read ge le) arg (range i) read
  refine ⟨?_, Scan.hit_exact rfl rfl ptr cursor (by omega)⟩
  by_cases eq : xs i = convertInt .u8 c <;> simpa [matchByte,eq] using cmp

private def read (id : ident) :=
  Pointer.loadCode Copy.byte (Scan.byteAddress (localPlace id voidPtr)
    (localPlace LibcMemcmp.cursorId (intType .u64)))

def delta := LibcMemcmp.subtractBytes (read LibcMemcmp.leftId) (read LibcMemcmp.rightId)

variable {w : Contents} {xs ys : Bytes n} {a : CDynamicMemoryBlock h ⟨byte,count⟩}
    {b : CDynamicMemoryBlock h ⟨byte,count'⟩}

private theorem read_exact {id : ident} (s : Slice w a start xs)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (base : Resident e m (.address id .Tvoid (ids a.id) (sizeWord start)))
    (i : Fin n) (le : temp_env)
    (cursor : ExactValue ge e le m (localPlace LibcMemcmp.cursorId (intType .u64))
      (intValue .u64 i.val)) :
    ExactValue ge e le m (read id) (intValue .u8 (xs i)) := by
  have cap := s.bound
  have ptr : ExactValue ge e le m (localPlace id voidPtr)
      (.Vptr (ids a.id) (sizeWord start)) := base.read ge le
  exact Scan.load_byte (Scan.address_exact rfl rfl ptr cursor (by omega))
    (LibcMemcmp.load_slice s world agree i)

/-- Both operands use the same preserved contents, including for overlapping slices. -/
theorem delta_exact (ok : ValidContents h w)
    (sa : Slice w a start xs) (sb : Slice w b off ys)
    (world : Realizes h ids initial) (agree : Agrees h w ids initial)
    (active : Active ge decls initial e m)
    (left : Resident e m (.address LibcMemcmp.leftId .Tvoid (ids a.id) (sizeWord start)))
    (right : Resident e m (.address LibcMemcmp.rightId .Tvoid (ids b.id) (sizeWord off)))
    (i : Fin n) (le : temp_env)
    (cursor : ExactValue ge e le m (localPlace LibcMemcmp.cursorId (intType .u64))
      (intValue .u64 i.val)) :
    InRange .s32 (xs i - ys i) ∧
    ExactValue ge e le m delta (intValue .s32 (xs i - ys i)) := by
  have now := world.unchanged active.preserves
  have known : Agrees h w ids m := agree.unchanged active.preserves
  exact LibcMemcmp.subtractBytes_exact rfl rfl
    (read_exact sa now known left i le cursor) (read_exact sb now known right i le cursor)
    (sa.range ok i) (sb.range ok i)

end Tests.LibcRecoveredProbe
