import LeanC.FieldConstruction
import Examples.SourceScalar

/-! The nested struct and union example has no target dependencies. -/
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
abbrev slots := [Container, CUInt64Type,
  CFunctionType (CVarScope.cons CUInt8Type .nil) false CInt32Type]
def base : CVarRef (ScopedDraft slots) Container := ⟨0, rfl⟩

/-- The same record occurs directly and through a union. -/
example : (declarations false 6 table).map Prod.fst = [4,5,6] := by decide

def selectFrom {scope : List Type} (start : CExpr (ScopedDraft scope) Container) :
    CExpr (ScopedDraft scope) CInt16Type :=
  let container : Container := (CStructType.cons Record (.cons Alternatives .nil)).named 6
  let union : Alternatives := .mk (.cons Record (.cons CUInt64Type .nil))
  let nested := union.field (container.field start 1 (α := Alternatives)) 0 (α := Record)
  CExpr.bitfield nested 2 (α := CUInt16Type) (n := 5) (valid := by decide) rfl

theorem selectionFrom {scope : List Type} (start : CExpr (ScopedDraft scope) Container) :
    SelectionFrom start (selectFrom start) [1,0,2] := by
  letI : HasStructField Container 1 Alternatives := ⟨rfl⟩
  letI : HasStructField Alternatives 0 Record := ⟨rfl⟩
  letI : HasStructField Record 2 Packed := ⟨rfl⟩
  letI : CFieldResult Packed CInt16Type := .bitfield (inferInstance : CBitfieldCarrier CUInt16Type) 5 (by decide)
  exact .field (.field (.field .here 1 Alternatives) 0 Record) 2 Packed

def term := selectFrom (.var base)

theorem selection : LocalSelection base term [1,0,2] := selectionFrom (.var base)

theorem selectedField : FieldAccess base term [1,0,2] false 6 false table (.sliceRead .u16 5) :=
  accessField false 6 false table selection
    ⟨⟨⟨rfl,_,rfl,rfl,rfl,rfl⟩,_,rfl,rfl,rfl,rfl⟩,_,rfl,rfl,rfl,rfl⟩ _

theorem measured : FieldLayout.table (declarations false 6 table) 6 = (16,8) ∧
    FieldLayout.locate (FieldLayout.table (declarations false 6 table))
      (root false 6 false table) term = some (10,0) := by decide

abbrev limits := ((ScopedDraft.empty slots).requiring (.time TimeComplexity_O1)).requiring
    (.memory MemoryComplexity_O1)

theorem oversized :
    let large := (inferInstance : MemberEncodings [CGlobalStaticMemoryBlock CUInt64Type 2305843009213693952])
    ¬ (FieldLayout.table (declarations false 1 large) 1).1 ≤ 18446744073709551615 := by decide

end Examples.NativeComposite

namespace Examples.NativeResources.Field
open LeanC LeanC.Clight LeanC.Clight.ObjectModel LeanC.Native.Aggregate
open Examples.NativeComposite

abbrev raw (x : Fin 65536) := (x.val : Int)
def result (x : Fin 65536) := raw x % 32

theorem initialized (x : Fin 65536) : rawRange (.sliceRead .u16 5) (raw x) := by
  change 0 ≤ (x.val : Int) ∧ (x.val : Int) < 65536
  omega

theorem original (x : Fin 65536) : selectedField.observe (raw x) = some (result x) := by
  rw [FieldAccess.observe, measured.2, Option.bind_some]
  have domain : (FieldRead.sliceRead .u16 5).Admits 0 (raw x) :=
    ⟨by decide,by decide,by decide,by decide,initialized x⟩
  obtain ⟨z,h⟩ := (readFieldValue_domain _ _ _).mpr domain
  rw [h]
  rw [readFieldValue] at h
  split at h
  · cases Option.some.inj h
    change some (((raw x).fdiv 1 - 0).fmod 32 + 0) = some (raw x % 32)
    rw [Int.fdiv_eq_ediv_of_nonneg _ (by decide), Int.ediv_one, Int.sub_zero,
      Int.fmod_eq_emod_of_nonneg _ (by decide), Int.add_zero]
  · cases h

theorem readReady : selectedField.PreparedRead limits raw result :=
  selectedField.prepareReadConstant raw result original

end Examples.NativeResources.Field

namespace Examples.NativeUpdates
open LeanC LeanC.Clight LeanC.Native.Aggregate
open Examples.NativeComposite Examples.NativeResources.Field

abbrev Input := Fin 65536 × Examples.NativeControl.Wide.Input

def bindings (i : Input) : IntegerBindings := fun j =>
  if j = 1 then some (.u64, i.2.val) else none

def rhs : CheckedInteger (ScopedDraft slots) bindings (.fixed .u64) (fun i => i.2.val) :=
  .temp _ ⟨1, rfl⟩ (fun _ => rfl) (fun i => i.2.property)

theorem writeReady : selectedField.PreparedUpdate limits (fun i => raw i.1) rhs :=
  selectedField.prepareUpdateConstant (fun i => raw i.1) (fun i => initialized i.1) rhs

end Examples.NativeUpdates

namespace Examples.SignedSlice
open LeanC LeanC.Clight LeanC.Native.Aggregate

/-- Five bits leave insufficient room for the four-bit field. The last
field starts at bit four of the second byte. Its top bit is the sign. -/
abbrev Last := CBitfield CInt8Type 3
abbrev Members := [CBitfield CUInt8Type 5, CBitfield CInt8Type 4, Last]
abbrev Record := CStructType Members (some 7)
abbrev fields := (inferInstance : MemberEncodings Members)
def base : CVarRef (ScopedDraft [Record]) Record := ⟨0,rfl⟩

def term : CExpr (ScopedDraft [Record]) CInt8Type :=
  CExpr.bitfield (.var base) 2 (α := CInt8Type) (n := 3) (valid := by decide) rfl

theorem selection : LocalSelection base term [2] := by
  letI : HasStructField Record 2 Last := ⟨rfl⟩
  letI : CFieldResult Last CInt8Type :=
    .bitfield (inferInstance : CBitfieldCarrier CInt8Type) 3 (by decide)
  exact .field .here 2 Last

theorem field : FieldAccess base term [2] false 7 false fields (.sliceRead .s8 3) :=
  accessField false 7 false fields selection ⟨rfl,_,rfl,rfl,rfl,rfl⟩ _

theorem measured :
    FieldLayout.locate (FieldLayout.table (declarations false 7 fields))
      (root false 7 false fields) term = some (1,4) ∧ field.observe 112 = some (-1) ∧
      field.observe 256 = none := by decide

def raw (x : Fin 256) : Int := x.val

theorem valid (x : Fin 256) : rawRange (.sliceRead .s8 3) (raw x) := by
  change 0 ≤ (x.val : Int) ∧ (x.val : Int) < 256
  omega

theorem ready :
    field.PreparedRead (((ScopedDraft.empty [Record]).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) raw (fun x => field.result (raw x) (valid x)) :=
  field.prepareCarrierConstant raw valid

end Examples.SignedSlice
