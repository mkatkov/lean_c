import LeanC.Construction
import Examples.NativeLimits

namespace Examples.NativeArrayField
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open LeanC.Native.Aggregate LeanC.Native.Resource
open Examples.NativeResources (EventLimit observable)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Cfrontend.Ctypes (sizeof)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

abbrev Items := CGlobalStaticMemoryBlock CUInt16Type 3
abbrev Record := CStructType [CUInt8Type,Items,CUInt16Type] (some 1)
abbrev Choice := CUnionType [Record,CUInt16Type] (some 2)
abbrev Members := [CUInt32Type,Choice]
abbrev Container := CStructType Members (some 3)
abbrev fields := (inferInstance : MemberEncodings Members)
abbrev slots := [Container,CInt32Type]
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

def checked := certifyPath false 3 false fields selection
  ⟨⟨⟨rfl,_,rfl,rfl,rfl,rfl⟩,_,rfl,rfl,rfl,rfl⟩,_,rfl,rfl,rfl,rfl⟩

theorem path : PathCorrect base items [1,0,1] false 3 false fields checked.val.1 checked.val.2 :=
  checked.property

def layouts : program :=
  ⟨[],[],tempId 0,(declarations false 3 fields).map lowerRow,checked.val.1,path.registration⟩
abbrev ge := globalenv layouts
abbrev parent := annotation (root false 3 false fields)

theorem layout : intOfZ (sizeof checked.val.1 parent) = 16 ∧
    coordinates checked.val.1 checked.val.2.2 = some (6,.Full) := by decide +kernel

theorem small : FitsPointer checked.val.1 parent := by
  unfold FitsPointer
  rw [layout.1]
  decide

theorem plain : PlainArray checked.val.2.1 element 3 := ⟨rfl,rfl⟩

/-- The trailing U16 is at byte 12. Its bytes are outside the array
even though the enclosing block is still accessible there. -/
theorem past : ¬InField checked.val.1 (annotation checked.val.2.1) 6 (zOfInt 12) :=
  plain.outside _ 6 (j := 3) (Nat.le_refl _)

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


def temps (x : Input) : temp_env := PTree.set (tempId 1) (intValue .s32 x.val) (PTree.empty _)

theorem matched (x : Input) : IntegerMatches (bindings x) (temps x) := by
  intro i kind z h
  unfold bindings at h
  split at h <;> try contradiction
  subst i
  cases Option.some.inj h
  exact PTree.gss _ _ _

theorem fresh (x : Input) : Control.FreshFor (tempId 2) (bindings x) := by
  intro i kind z h
  unfold bindings at h
  split at h
  · subst i; decide
  · contradiction

abbrev ctx := CContext.setResource (ScopedDraft.empty slots) (EventLimit.mk 0)
abbrev rules : Rules ctx.rs := .cons observable .nil
abbrev Values := Fin 3 → Fin 65536
def data (vs : Values) (i : Fin 3) : Int := (vs i).val

def read (vs : Values) := certifyArrayIndexAtIn (resources := sourceResources) ctx rules (fun _ => 32)
  (fun x => data vs (index x)) path guardIndex index (tempId 2)
  (bindings := bindings) (tests := fun _ => 1) selected fresh small plain

def fixed (vs : Values) (i : Fin 3) := certifyArrayIndexIn (resources := sourceResources) ctx rules (fun _ : Unit => 32)
  (fun _ => data vs i) path i (tempId 2) small plain

theorem costs (vs : Values) (i : Fin 3) (n : Nat) :
    (read vs).steps.val n = 2 ∧ (fixed vs i).steps.val n = 1 ∧
    (read vs).space.peak.val n = 0 ∧ (read vs).space.retained.val n = 0 :=
  ⟨rfl,rfl,rfl,rfl⟩

abbrev locals := [(tempId 0,parent)]

/-- One allocation and initialization supports all indices and input
values. A skipped negative index is never used in pointer arithmetic. -/
theorem all_inputs (vs : Values) (initial : mem) :
    ∃ e m next after, alloc_variables ge empty_env initial locals e m ∧
      fillArray element initial.nextblock 6 (data vs) m (List.finRange 3) = some next ∧
      Mem.free_list next (blocks_of_env ge e) = some after ∧
      (∀ x xi fn k, let start := state.State fn (read vs).code k e (temps x) next
        Total xi ge start fun xs last =>
          last = .State fn .Sskip k e
            (PTree.set (tempId 2) (intValue .u16 (data vs (index x))) (temps x)) next ∧
          Budget start xs last 2 0 0 ∧ (events xs).length = 0) ∧
      (∀ (i : Fin 3) le (v : val),
        ¬eval_expr ge e le after (indexedField element checked.val.2.2 (integerLiteral .u64 i.val)) v) := by
  obtain ⟨e,m,allocated⟩ := allocate_frame ge empty_env initial locals
  have valid (i : Fin 3) : scalarRange element.kind (data vs i) := by
    change 0 ≤ ((vs i).val : Int) ∧ ((vs i).val : Int) < 65536
    omega
  obtain ⟨off,next,after,placed,stored,live,free,_,init⟩ := path.initialize_array small plain
    (pos := 0) rfl allocated (List.nodup_cons.mpr ⟨List.not_mem_nil,.nil⟩) rfl (data vs) valid
  cases Option.some.inj (placed.symm.trans layout.2)
  refine ⟨e,m,next,after,allocated,stored,free,?_,?_⟩
  · intro x xi fn k start
    apply ((read vs).guarantees x xi ge fn k e (temps x) next ⟨init (index x),matched x⟩).weaken
    rintro xs last ⟨⟨le',out,eq,⟨_,same,_,answer,_⟩,_⟩,budget,extra⟩
    refine ⟨?_,budget,Nat.eq_zero_of_le_zero extra.1⟩
    rw [eq,same,answer]
    rfl
  · intro i le v
    exact live.element_after_release plain path.targetType small free i
      (plain.index_range live.range small i) rfl (integerLiteral_exact .u64 i.val) v

end Examples.NativeArrayField
