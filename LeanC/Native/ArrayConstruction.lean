import LeanC.ArrayConstruction
import LeanC.Native.FieldConstruction
import LeanC.Native.CertifiedArrayField

namespace LeanC.Native.Aggregate.ArrayAccess
open LeanC.Clight LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {S : Type} [IsCType S] {d : ScalarDecl} {n : Nat}
    {base : CVarRef (ScopedDraft scope) S}
    {source : CExpr (ScopedDraft scope) (CGlobalStaticMemoryBlock d.type n)}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {ctx : ScopedDraft scope} {I : Type u} {values : I → Fin n → Option Int} {value : I → Int}
variable {a : ArrayAccess d base source path u' tag v ds} {j : Fin n}

theorem selected (a : ArrayAccess d base source path u' tag v ds) :
    PlainArray a.lower.val.2.1 d n := by
  obtain ⟨s,found,ok⟩ := a.plain
  rw [FieldLayout.selected a.lower.property] at found
  cases Option.some.inj found
  exact ok

theorem arrayAt (a : ArrayAccess d base source path u' tag v ds) {x : Int}
    (measured : FieldLayout.locate (FieldLayout.table (declarations u' tag ds))
      (root u' tag v ds) source = some (x,0)) :
    coordinates a.lower.val.1 a.lower.val.2.2 = some (x,.Full) := by
  obtain ⟨bf,coord,slice,_⟩ := a.atPosition measured
  obtain rfl := a.selected.full slice
  exact coord

/-- Construct one frame for all known cells at this input. Filling a hole
with zero only supplies a witness. An unknown cell cannot be selected
by the source read, and no initial zero is assumed during execution. -/
theorem initializedIn (a : ArrayAccess d base source path u' tag v ds)
    {ge : genv} {e : env} {initial m : mem} (same : ge.genv_cenv = a.lower.val.1)
    (alloc : alloc_variables ge empty_env initial
      [(tempId base.toNat,annotation (root u' tag v ds))] e m)
    (data : Fin n → Option Int)
    (valid : ∀ j x, data j = some x → scalarRange d.kind x) :
    ∃ next after off,
      FieldLayout.locate (FieldLayout.table (declarations u' tag ds)) (root u' tag v ds)
        source = some (off,0) ∧
      Mem.free_list next (blocks_of_env ge e) = some after ∧
      ∀ j x, data j = some x → ArrayEntry base.toNat (root u' tag v ds) a.lower.val.1
        a.lower.val.2.2 d j x ge e next := by
  have range (j : Fin n) : scalarRange d.kind ((data j).getD 0) := by
    cases h : data j with
    | some x => exact valid j x h
    | none =>
      cases d.kind with
      | scalarInt k => cases k <;> unfold scalarRange <;> decide
      | scalarFloat f => cases f <;> unfold scalarRange <;> decide
  obtain ⟨off,next,after,placed,_,_,released,_,cells⟩ :=
    a.lower.property.initialize_array a.small a.selected same alloc
      (List.nodup_cons.mpr ⟨List.not_mem_nil,.nil⟩) (pos := 0) rfl _ range
  refine ⟨next,after,off,a.located placed,released,?_⟩
  intro j x h
  have entry := cells j
  rw [h] at entry
  exact entry

theorem initialized (a : ArrayAccess d base source path u' tag v ds)
    (initial : mem) (data : Fin n → Option Int)
    (valid : ∀ j x, data j = some x → scalarRange d.kind x) :
    ∃ e m after off,
      FieldLayout.locate (FieldLayout.table (declarations u' tag ds)) (root u' tag v ds)
        source = some (off,0) ∧
      Mem.free_list m (blocks_of_env a.globals e) = some after ∧
      ∀ j x, data j = some x → ArrayEntry base.toNat (root u' tag v ds) a.lower.val.1
        a.lower.val.2.2 d j x a.globals e m := by
  let vars := [(tempId base.toNat,annotation (root u' tag v ds))]
  obtain ⟨e,m,alloc⟩ := allocate_frame a.globals empty_env initial vars
  exact ⟨e,a.initializedIn rfl alloc data valid⟩

def PreparedIndex.assign (h : a.PreparedIndex ctx values j value)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :=
  certifyArrayIndexIn ctx extras size value a.lower.property j h.resources
    (tempId scope.length) a.small a.selected

theorem PreparedIndex.covered (h : a.PreparedIndex ctx values j value)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (initial : mem := Mem.empty) :
    (h.assign size extras).Covered := by
  refine ⟨h.read.domain,?_⟩
  intro i
  obtain ⟨e,m,_,_,_,_,entries⟩ := a.initialized initial (values i) (h.read.valid i)
  exact ⟨Main.noProviders,a.globals,e,PTree.empty _,m,entries _ _ (h.read.selected i)⟩

variable {sz : CIntSize} {sg : Bool} {ix : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {tree : Control ix} {env : I → IntegerBindings} {index : I → Fin n}

def PreparedRead.assign (h : a.PreparedRead ctx values tree env index value)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :=
  Certified.fromProof (tree.emit (arrayRead d a.lower.val.2.2 (tempId scope.length))) (controlCosts tree)
    ⟨certifyArrayIndexAtIn ctx h.resources extras size value a.lower.property tree index (tempId scope.length)
      (bindings := fun i => (env i).inScope scope) (tests := fun i => (h.run i).choose)
      (fun i => (h.run i).choose_spec.inScope) (fun i => (env i).fresh scope) a.small a.selected,
      rfl,rfl⟩

theorem PreparedRead.covered (h : a.PreparedRead ctx values tree env index value)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (initial : mem := Mem.empty) :
    (h.assign size extras).Covered := by
  refine ⟨h.read.domain,?_⟩
  intro i
  obtain ⟨e,m,_,_,_,_,entries⟩ := a.initialized initial (values i) (h.read.valid i)
  exact ⟨Main.noProviders,a.globals,e,_,m,entries _ _ (h.read.selected i),(env i).initialized scope⟩

end LeanC.Native.Aggregate.ArrayAccess
