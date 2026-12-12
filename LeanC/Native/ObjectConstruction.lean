import LeanC.ObjectConstruction
import LeanC.Native.Coverage
import LeanC.Native.FrameBudget

namespace LeanC.Clight
open ObjectModel LeanC.Native LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

private theorem local_sizes (ge : genv) (ds : List FrameDecl) (start : Nat) :
    frameBytes ge (Frame.declarations Frame.localDecl start ds) =
      (ds.map FrameDecl.localBytes).sum := by
  induction ds generalizing start with
  | nil => rfl
  | cons hd tl ih =>
    cases hd with
    | temp d =>
      simp only [Frame.declarations,Frame.localDecl,List.map_cons,List.sum_cons,
        FrameDecl.localBytes,Nat.zero_add]
      exact ih (start+1)
    | localVar d =>
      unfold frameBytes at *
      simp only [Frame.declarations,Frame.localDecl,List.map_cons,List.sum_cons,
        FrameDecl.localBytes,(scalar_layout ge.genv_cenv d).1,ih]

variable {scope : List Type} {frame : ObjectFrame (ScopedDraft scope)}
    {ctx : ScopedDraft scope} {d : ScalarDecl} {r : LocalObjectRef frame d}

theorem ObjectFrame.bytes_exact (f : ObjectFrame (ScopedDraft scope)) (ge : genv) :
    frameBytes ge (Frame.locals f.slots) = f.bytes :=
  local_sizes ge f.slots 0

theorem ObjectFrame.fresh (f : ObjectFrame (ScopedDraft scope))
    (select : FrameDecl → Option ScalarDecl) :
    tempId scope.length ∉ (Frame.declarations select 0 f.slots).map Prod.fst := by
  intro member
  obtain ⟨j,_,eq,found⟩ := Frame.declaration_origin select 0 _ member
  obtain ⟨_,atSlot,_⟩ := Option.bind_eq_some_iff.mp found
  obtain ⟨lt,_⟩ := List.getElem?_eq_some_iff.mp atSlot
  have index := tempId_injective eq
  have len := congrArg List.length f.bindings
  rw [List.length_map] at len
  change f.slots.length = scope.length at len
  omega

namespace LocalObjectRef.Prepared

def assign (h : Prepared ctx r) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :=
  certifyLocalAddressIn ctx extras r h.resources (tempId scope.length)

theorem covered (h : Prepared ctx r) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    (h.assign extras).Covered := by
  refine ⟨⟨Mem.empty⟩,?_⟩
  intro initial
  let ge := globalenv ⟨[],[],tempId 0,[],PTree.empty _,rfl⟩
  obtain ⟨e,m,run⟩ := (certifyLocalAddress r).property.allocate ge initial
  exact ⟨Main.noProviders,ge,e,PTree.empty _,m,run⟩

/-- The frame is charged once on entry. Taking an address allocates no
further storage. Exit preserves the caller and revokes all permissions
on the selected local, including maximal permissions. -/
theorem implements (h : Prepared ctx r) (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (ge : genv) (initial : mem) :
    let b := addressBlock r initial
    let dst := tempId scope.length
    let code := (h.covered extras).deliver.val
    ∃ e m after,
      alloc_variables ge empty_env initial (Frame.locals frame.slots) e m ∧
      Extra initial m frame.bytes ∧ ObjectExtent m b (scalarObjectBytes d.kind) ∧
      Mem.free_list m (blocks_of_env ge e) = some after ∧ Extra initial after 0 ∧
      Mem.unchanged_on (fun loc _ => Mem.valid_block initial loc) initial after ∧
      (∀ ofs k p, 0 ≤ intOfZ ofs ∧ intOfZ ofs < scalarObjectBytes d.kind →
        ¬ Mem.perm after b ofs k p) ∧
      ∀ xi fn k le, let start := state.State fn code k e le m
        Total xi ge start fun xs last =>
          last = .State fn .Sskip k e (PTree.set dst (.Vptr b Ptrofs.zero) le) m ∧
          events xs = E0 ∧ Budget start xs last 1 0 0 ∧
          extras.Holds ctx.store 0 start xs last := by
  intro b dst code
  have cert := (certifyLocalAddress r).property
  obtain ⟨e,m,alloc⟩ := cert.allocate ge initial
  obtain ⟨after,freed⟩ := cert.release alloc
  have unique := Frame.names_unique Frame.localDecl 0 frame.slots
  have entry := Extra.frame alloc
  rw [frame.bytes_exact] at entry
  refine ⟨e,m,after,alloc,entry,(local_binding r alloc).2.2,freed,
    Extra.released alloc unique (.same _) freed,?_,cert.revoked alloc freed,?_⟩
  · exact Mem.unchanged_on_trans _ _ _ _ (Static.preserves_entry alloc _)
      (frame_release_unchanged alloc unique freed)
  intro xi fn k le start
  apply Total.weaken ((h.covered extras).deliver.property.2.2.2.2 initial xi ge fn k e le m alloc)
  intro xs last run
  obtain ⟨⟨_,_,finish,silent,rfl,rfl⟩,budget,extra⟩ := run
  exact ⟨finish,silent,budget,extra⟩

end LocalObjectRef.Prepared
end LeanC.Clight
