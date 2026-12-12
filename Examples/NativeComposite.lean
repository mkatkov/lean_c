import Examples.NativeScalar
import LeanC.Clight.FieldReads
import LeanC.Clight.StaticLiterals

namespace Examples.NativeComposite
open LeanC LeanC.Clight LeanC.Native.Aggregate

abbrev Packed := CBitfield CUInt16Type 5
abbrev Fields := [CUInt8Type, CBitfield CUInt16Type 0 true, Packed]
abbrev Record := CStructType Fields (some 4)
abbrev Alternatives := CUnionType [Record, CUInt64Type] (some 5)
abbrev Members := [Record, Alternatives]
abbrev Container := CStructType Members (some 6)
abbrev table := (inferInstance : MemberEncodings Members)
/-- The container is local 0. Temporary 1 supplies the input for the update. -/
abbrev slots := [Container, CUInt64Type]
def base : CVarRef (ScopedDraft slots) Container := ⟨0, rfl⟩

/-- The same record occurs directly and through a union. -/
example : (declarations false 6 table).map Prod.fst = [4,5,6] := by decide

def term : CExpr (ScopedDraft slots) CInt16Type :=
  let container : Container := (CStructType.cons Record (.cons Alternatives .nil)).named 6
  let union : Alternatives := .mk (.cons Record (.cons CUInt64Type .nil))
  let nested := union.field (container.field (.var base) 1 (α := Alternatives)) 0 (α := Record)
  CExpr.bitfield nested 2 (α := CUInt16Type) (n := 5) (valid := by decide) rfl

theorem selection : LocalSelection base term [1,0,2] := by
  letI : HasStructField Container 1 Alternatives := ⟨rfl⟩
  letI : HasStructField Alternatives 0 Record := ⟨rfl⟩
  letI : HasStructField Record 2 Packed := ⟨rfl⟩
  letI : CFieldResult Packed CInt16Type := .bitfield (inferInstance : CBitfieldCarrier CUInt16Type) 5 (by decide)
  exact .field (.field (.field .here 1 Alternatives) 0 Record) 2 Packed

def checked := certifyPath false 6 false table selection
  ⟨⟨⟨rfl, _, rfl, rfl, rfl, rfl⟩, _, rfl, rfl, rfl, rfl⟩, _, rfl, rfl, rfl, rfl⟩

theorem nested_exact : PathCorrect base term [1,0,2] false 6 false table checked.val.1 checked.val.2 :=
  checked.property

open CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq

theorem extent : intOfZ (sizeof checked.val.1 (annotation (root false 6 false table))) = 16 := by
  decide +kernel

theorem fits : FitsPointer checked.val.1 (annotation (root false 6 false table)) := by
  unfold FitsPointer
  rw [extent]
  decide

/-- The inner record starts at byte 8. Zero-width padding moves the
five-bit slice to a fresh two-byte carrier at byte 10. -/
theorem offset : coordinates checked.val.1 checked.val.2.2 =
    some (10, .Bits .I16 .Unsigned .Z0 (zOfInt 5)) := by
  decide +kernel

theorem readable_field : readable checked.val.2.1 = some (.sliceRead .u16 5) := rfl

/-- Reusing a tag for the union and the record it contains must fail. -/
example : ¬∃ ce, Built (declarations true 4 (inferInstance : MemberEncodings [Record])) ce := by
  rw [declarations_iff]
  decide

end Examples.NativeComposite
