import LeanC.ArrayConstruction

namespace Examples.NativeArrayField
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Aggregate

abbrev Items := CGlobalStaticMemoryBlock CUInt16Type 3
abbrev Record := CStructType [CUInt8Type,Items,CUInt16Type] (some 1)
abbrev Choice := CUnionType [Record,CUInt16Type] (some 2)
abbrev Members := [CUInt32Type,Choice]
abbrev Container := CStructType Members (some 3)
abbrev fields := (inferInstance : MemberEncodings Members)
abbrev slots := [Container,CInt32Type,
  CFunctionType (CVarScope.cons CUInt8Type .nil) false CInt64Type,
  CFunctionType (CVarScope.cons CInt32Type .nil) false CInt32Type]
abbrev element := ScalarDecl.integer (.fixed .u16)
def base : CVarRef (ScopedDraft slots) Container := ⟨0,rfl⟩

def items : CExpr (ScopedDraft slots) Items :=
  let container : Container := (CStructType.cons CUInt32Type (.cons Choice .nil)).named 3
  let union : Choice := .mk (.cons Record (.cons CUInt16Type .nil))
  let nested := union.field (container.field (.var base) 1 (α := Choice)) 0 (α := Record)
  let recd : Record := (CStructType.cons CUInt8Type (.cons Items (.cons CUInt16Type .nil))).named 1
  recd.field nested 1

theorem selection : LocalSelection base items [1,0,1] := by
  letI : HasStructField Container 1 Choice := ⟨rfl⟩
  letI : HasStructField Choice 0 Record := ⟨rfl⟩
  letI : HasStructField Record 1 Items := ⟨rfl⟩
  exact .field (.field (.field .here 1 Choice) 0 Record) 1 Items

theorem selectedArray : ArrayAccess element base items [1,0,1] false 3 false fields :=
  ⟨⟨selection,⟨⟨⟨rfl,_,rfl,rfl,rfl,rfl⟩,_,rfl,rfl,rfl,rfl⟩,_,rfl,rfl,rfl,rfl⟩,
      by decide, by decide⟩,_,rfl,rfl,rfl⟩

theorem measured : FieldLayout.table (declarations false 3 fields) 3 = (16,4) ∧
    FieldLayout.locate (FieldLayout.table (declarations false 3 fields))
      (root false 3 false fields) items = some (6,0) := by decide

abbrev Input := { x : Int // InRange .s32 x ∧ x < 3 }
def bindings (x : Input) : IntegerBindings :=
  fun i => if i = 1 then some (.s32,x.val) else none

def input : CheckedInteger (ScopedDraft slots) bindings (.fixed .s32) Subtype.val :=
  .temp _ ⟨1,rfl⟩ (fun _ => rfl) (fun x => x.property.1)

def zero : CheckedInteger (ScopedDraft slots) bindings (.fixed .s32) (fun _ => 0) :=
  .literal .s32 0
def negative := CheckedInteger.compare .lessThan input zero
def guardIndex := Control.tern (.integer negative.term) (.integer zero.term) (.integer input.term) rfl

def index (x : Input) : Fin 3 := ⟨x.val.toNat,by have := x.property.2; omega⟩

theorem selected (x : Input) : Control.EvalIn (bindings x) guardIndex (index x).val 1 := by
  have test := Control.EvalIn.checked negative x
  change Control.EvalIn _ _ (compareAt .lessThan .s32 x.val 0) _ at test
  rw [compareAt,convert_preserves x.property.1,convert_preserves (show InRange .s32 0 by decide)] at test
  change Control.EvalIn _ _ (if decide (x.val < 0) then 1 else 0) _ at test
  by_cases neg : x.val < 0
  · rw [ite_eq_left (decide_eq_true neg)] at test
    rw [show ((index x).val : Int) = 0 by simp [index]; omega]
    exact .yes test (by decide) (Control.EvalIn.checked zero x)
  · rw [ite_eq_right (by simp [neg])] at test
    rw [show ((index x).val : Int) = x.val by simp [index,Int.toNat_of_nonneg (by omega : 0 ≤ x.val)]]
    exact .no test (Control.EvalIn.checked input x)

abbrev Values := Fin 3 → Fin 65536
def data (vs : Values) (i : Fin 3) : Int := (vs i).val

instance : Nonempty Input := ⟨⟨0,by decide⟩⟩

abbrev limits := ((ScopedDraft.empty slots).requiring (.time TimeComplexity_O1)).requiring
    (.memory MemoryComplexity_O1)

theorem data_valid (vs : Values) (i : Fin 3) : scalarRange element.kind (data vs i) := by
  change 0 ≤ ((vs i).val : Int) ∧ ((vs i).val : Int) < 65536
  omega

theorem readReady (vs : Values) :
    selectedArray.PreparedRead limits (fun _ i => some (data vs i))
      guardIndex bindings index (fun x => data vs (index x)) :=
  selectedArray.prepareReadConstant (ArrayAccess.reads (fun _ => data_valid vs))
    (fun x => ⟨_,selected x⟩)

theorem fixedReady (vs : Values) (j : Fin 3) :
    selectedArray.PreparedIndex limits (fun (_ : Unit) i => some (data vs i))
      j (fun _ => data vs j) :=
  selectedArray.prepareIndexConstant (ArrayAccess.reads (fun _ => data_valid vs))

/-- The negative branch selects element zero. Supplying the other
two cells cannot justify a read on the full input domain. -/
theorem missing_zero (vs : Values) (answer : Input → Int) :
    ¬ selectedArray.PreparedRead limits
      (fun _ i => if i.val = 0 then none else some (data vs i))
      guardIndex bindings index answer := by
  intro prepared
  have bad := prepared.read.selected ⟨-1,by decide⟩
  change none = some _ at bad
  contradiction

end Examples.NativeArrayField
