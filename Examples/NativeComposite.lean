import Examples.SourceFields
import LeanC.Native.FieldConstruction
import Examples.NativeScalar
import LeanC.Clight.FieldReads
import LeanC.Clight.StaticLiterals

namespace Examples.NativeComposite
open LeanC LeanC.Clight LeanC.Native.Aggregate

def checked := selectedField.lower

theorem nested_exact : PathCorrect base term [1,0,2] false 6 false table checked.val.1 checked.val.2 :=
  checked.property

open CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq

theorem extent : intOfZ (sizeof checked.val.1 (annotation (root false 6 false table))) = 16 := by
  exact congrArg Prod.fst ((FieldLayout.root_eq nested_exact.registration false).symm.trans measured.1)

theorem fits : FitsPointer checked.val.1 (annotation (root false 6 false table)) :=
  selectedField.small

/-- The inner record starts at byte 8. Zero-width padding moves the
five-bit slice to a fresh two-byte carrier at byte 10. -/
theorem offset : coordinates checked.val.1 checked.val.2.2 =
    some (10, .Bits .I16 .Unsigned .Z0 (zOfInt 5)) := by
  obtain ⟨sz,sg,ty,coord⟩ := selectedField.bitsAt measured.2
  cases ty
  exact coord

theorem readable_field : readable checked.val.2.1 = some (.sliceRead .u16 5) :=
  selectedField.readable_field

/-- Reusing a tag for the union and the record it contains must fail. -/
example : ¬∃ ce, Built (declarations true 4 (inferInstance : MemberEncodings [Record])) ce := by
  rw [declarations_iff]
  decide

end Examples.NativeComposite

namespace Examples.SignedSlice

def delivered := (ready.covered (fun _ => 8) .nil).deliver

end Examples.SignedSlice
