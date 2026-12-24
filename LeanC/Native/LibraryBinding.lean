import LeanC.Contract.Provider
import LeanC.Native.LibraryExport
import LeanC.Native.HeapCoverage

/-! Resolve a stored binding and its provider in the same linked image.
The library supplies the initial memory witness for each valid heap. -/
namespace LeanC.CProgram.LibraryRegistry
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.LibcScan
open LeanC.Native LeanC.Native.Resource LeanC.Native.Heap LeanC.Native.Aggregate
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {p : CProgram.{u}} {slot : Nat} (lib : p.LibraryRegistry)

theorem exported {f : CFunc.{u}} (found : programFindFunc p slot = some f) :
    let fn := libraryFunction (lib.bodies f (List.mem_of_getElem? found))
    checkedImport lib.linked (Static.poolId 0 slot) (type_of_fundef (.Internal fn)) = some fn := by
  have here := lib.atSlot found
  exact (checkedImport_iff lib.distinct).mpr ⟨List.mem_map_of_mem (f := Prod.fst) here,here,rfl⟩

variable (b : LocalBinding.Pointer) {ctx : Nat → ScopedDraft b.scope} (ready : b.Prepared ctx)
    (found : programFindFunc p slot = some (.withBinding b.body (.pointer b ready)))

include found in
theorem pointerExports :
    checkedImport lib.linked (Static.poolId 0 b.ref.toNat) LibcFunction.prototype =
      some (LibcFunction.definition b.ready) ∧
    checkedImport lib.linked (Static.poolId 0 slot) LocalBinding.Pointer.prototype =
      some (b.lower ready) := by
  have provider : programFindFunc p b.ref.toNat = some (.withTraversal .search b.ready) :=
    (CFunc.Binding.pointer_links (programFindFunc p) b ready).mp
      (lib.spec.linked _ (List.mem_of_getElem? found))
  exact ⟨lib.exported provider,lib.exported found⟩

include found in
/-- No target memory, temporary, or symbol-resolution premise is
required of a library user. This proves library invocation from Callstate. -/
theorem pointerAt {n start : Nat} {xs : Bytes n} {h : CHeap scalarTarget} {count needle : Int}
    {w : Contents} {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
    (ok : ValidContents h w) (a : LibcDifference.Slice w ref start xs)
    (arg : InRange .s32 needle) :
    let ge := globalenv lib.linked
    SearchBinding.Linked b.ref.toNat b.ready ge ∧
    ∃ first m fn, Genv.init_mem (Static.image lib.linked) = some first ∧
      checkedImport lib.linked (Static.poolId 0 slot) LocalBinding.Pointer.prototype = some fn ∧
      Resolves ge empty_env (Static.poolId 0 slot) (.Internal fn)
        (LibcFunction.params.map Prod.snd) (intType .s32) ∧
      let ids := frameBlock first.nextblock
      Realizes h ids m ∧ Agrees h w ids m ∧
      ∃ z visits reads, b.runs w ref start xs needle ⟨(),needle,z,needle,visits,reads⟩ ∧
        (b.spec start xs needle).ensures () needle z needle ∧
        (b.spec start xs needle).history ⟨(),needle,z,needle,visits,reads⟩ ∧
        ∀ xi : ExternalCalls, Returns standard b.cost n xi ge (.Internal fn)
          (LibcFunction.arguments (ids ref.id) start n needle) m (SearchBinding.result m z) := by
  obtain ⟨first,init⟩ := lib.memory
  obtain ⟨m,world,agree⟩ := (contents_iff (Volatile.symbols (globalenv lib.linked)) first).mp ok
  obtain ⟨provider,caller⟩ := lib.pointerExports b ready found
  have link : SearchBinding.Linked b.ref.toNat b.ready (globalenv lib.linked) :=
    checkedImport_resolves lib.distinct provider (PTree.gempty _ _)
  exact ⟨link,first,m,_,init,caller,checkedImport_resolves lib.distinct caller (PTree.gempty _ _),
    world,agree,(b.lowering ready).runs _ link ok a arg world agree⟩

/-- Registration supplies all lookup proofs and a realization of every
admitted prefix. All saved slots are internal to the delivered caller. -/
theorem continuedAt {b : LocalBinding.Pointer} (c : b.Block)
    {limits : Nat → ScopedDraft b.scope} (prepared : c.Prepared limits)
    (stored : programFindFunc p slot = some (.withBinding c.body (.continued c prepared)))
    {n start : Nat} {data : Nat → Int} {h : CHeap scalarTarget} {count needle : Int}
    {w : Contents} {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
    (ok : ValidContents h w)
    (full : LibcDifference.Slice w ref start
      (LocalBinding.Pointer.take data (c.checked.extent n)))
    (arg : InRange .s32 needle) (safe : c.Safe w ref start data n needle) :
    let ge := globalenv lib.linked
    SearchBinding.Linked b.ref.toNat b.ready ge ∧
    ∃ first m fn, Genv.init_mem (Static.image lib.linked) = some first ∧
      checkedImport lib.linked (Static.poolId 0 slot) LocalBinding.Pointer.prototype = some fn ∧
      Resolves ge empty_env (Static.poolId 0 slot) (.Internal fn)
        (LibcFunction.params.map Prod.snd) (intType .s32) ∧
      let ids := frameBlock first.nextblock
      Realizes h ids m ∧ Agrees h w ids m ∧
      let run := fun log => Contracts.Run.mk () w (c.answer data n needle)
        (c.final w ref.id start data n needle) log
      ∃ log, c.runs w ref start data n needle (run log) ∧
        (c.spec w ref start data n needle).history (run log) ∧
        ∀ xi : ExternalCalls, Returns standard c.cost n xi ge (.Internal fn)
          (LibcFunction.arguments (ids ref.id) start n needle) m
          (c.result ids ref w start data n needle m) := by
  obtain ⟨first,init⟩ := lib.memory
  obtain ⟨m,world,agree⟩ := (contents_iff (Volatile.symbols (globalenv lib.linked)) first).mp ok
  have links : CFunc.Binding.Links (programFindFunc p) (.continued c prepared) :=
    lib.spec.linked _ (List.mem_of_getElem? stored)
  obtain ⟨provider,selected⟩ := LocalBinding.Pointer.Block.links_iff.mp links
  have writers : c.Writers (globalenv lib.linked) := by
    intro slot ne used
    exact ⟨(b.writers slot).body.implementation,
      checkedImport_resolves lib.distinct (lib.exported (selected slot ne used)) (PTree.gempty _ _),
      (b.writers slot).forwards _⟩
  have link : SearchBinding.Linked b.ref.toNat b.ready (globalenv lib.linked) :=
    checkedImport_resolves lib.distinct (lib.exported provider) (PTree.gempty _ _)
  exact ⟨link,first,m,_,init,lib.exported stored,
    checkedImport_resolves lib.distinct (lib.exported stored) (PTree.gempty _ _),
    world,agree,(c.lowering prepared).runs _ link.provides writers ok full arg safe world agree⟩

end LeanC.CProgram.LibraryRegistry
