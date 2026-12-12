import Examples.SourceArrayField
import LeanC.Native.ArrayConstruction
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

def checked := selectedArray.lower

theorem path : PathCorrect base items [1,0,1] false 3 false fields checked.val.1 checked.val.2 :=
  checked.property

def layouts : program :=
  ⟨[],[],tempId 0,(declarations false 3 fields).map lowerRow,checked.val.1,path.registration⟩
abbrev ge := globalenv layouts
abbrev parent := annotation (root false 3 false fields)

theorem extent : intOfZ (sizeof checked.val.1 (annotation (root false 3 false fields))) = 16 := by
  have dims := FieldLayout.root_eq path.registration false
  rw [measured.1] at dims
  exact (Prod.mk.inj dims.symm).1

theorem layout : intOfZ (sizeof checked.val.1 parent) = 16 ∧
    coordinates checked.val.1 checked.val.2.2 = some (6,.Full) := by
  constructor
  · exact extent
  · unfold checked
    exact selectedArray.arrayAt measured.2

theorem small : FitsPointer checked.val.1 parent := selectedArray.small

theorem plain : PlainArray checked.val.2.1 element 3 := selectedArray.selected

/-- The trailing U16 is at byte 12. Its bytes are outside the array
even though the enclosing block is still accessible there. -/
theorem past : ¬InField checked.val.1 (annotation checked.val.2.1) 6 (zOfInt 12) :=
  plain.outside _ 6 (j := 3) (Nat.le_refl _)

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
abbrev bounded := CContext.setResource limits (EventLimit.mk 0)

theorem monitored (vs : Values) : selectedArray.PreparedRead bounded (fun _ i => some (data vs i))
    guardIndex bindings index (fun x => data vs (index x)) :=
  selectedArray.prepareRead bounded (readReady vs).read (readReady vs).run
    ((readReady vs).resources.transfer rfl)

theorem monitoredFixed (vs : Values) (j : Fin 3) :
    selectedArray.PreparedIndex bounded (fun (_ : Unit) i => some (data vs i)) j (fun _ => data vs j) :=
  selectedArray.prepareIndex bounded (fixedReady vs j).read ((fixedReady vs j).resources.transfer rfl)

def read (vs : Values) := (monitored vs).assign (fun _ => 32) rules
def fixed (vs : Values) (j : Fin 3) := (monitoredFixed vs j).assign (fun _ => 32) rules

def delivered (vs : Values) := ((monitored vs).covered (fun _ => 32) rules).deliver
def deliveredFixed (vs : Values) (j : Fin 3) := ((monitoredFixed vs j).covered (fun _ => 32) rules).deliver

theorem sameCode (vs : Values) (j : Fin 3) :
    (delivered vs).val = (read vs).code ∧ (deliveredFixed vs j).val = (fixed vs j).code := ⟨rfl,rfl⟩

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
            (PTree.set (tempId slots.length) (intValue .u16 (data vs (index x))) (temps x)) next ∧
          Budget start xs last 2 0 0 ∧ (events xs).length = 0) ∧
      (∀ (i : Fin 3) le (v : val),
        ¬eval_expr ge e le after (indexedField element checked.val.2.2 (integerLiteral .u64 i.val)) v) := by
  obtain ⟨e,m,allocated⟩ := allocate_frame ge empty_env initial locals
  have valid := data_valid vs
  obtain ⟨off,next,after,placed,stored,live,free,_,init⟩ := path.initialize_array small plain
    (pos := 0) rfl allocated (List.nodup_cons.mpr ⟨List.not_mem_nil,.nil⟩) rfl (data vs) valid
  cases Option.some.inj (placed.symm.trans layout.2)
  refine ⟨e,m,next,after,allocated,stored,free,?_,?_⟩
  · intro x xi fn k start
    have ready : IntegerMatches ((bindings x).inScope slots) (temps x) := by
      intro i kind z found
      exact matched x _ _ _ (IntegerBindings.inScope_slot found).2
    apply ((read vs).guarantees x xi ge fn k e (temps x) next ⟨init (index x),ready⟩).weaken
    rintro xs last ⟨⟨le',out,eq,⟨_,same,_,answer,_⟩,_⟩,budget,extra⟩
    refine ⟨?_,budget,Nat.eq_zero_of_le_zero extra.1⟩
    rw [eq,same,answer]
    rfl
  · intro i le v
    exact live.element_after_release plain path.targetType small free i
      (plain.index_range live.range small i) rfl (integerLiteral_exact .u64 i.val) v

end Examples.NativeArrayField
