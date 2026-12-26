import LeanC.Native.LibraryBinding

/-! Every invocation in a checked library has a callable implementation
in that library's own global environment. The induction follows source
imports. It never inlines a child into the calling function. -/
namespace LeanC.CProgram.LibraryRegistry
open LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.Native LeanC.Native.Resource LeanC.Native.Heap
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {p : CProgram.{u}} (reg : p.LibraryRegistry) {b : Procedure}
    {slot : Nat}

section
variable {route : Procedure.Route} (proof : b.Invocation route)
    (found : programFindFunc p slot = some (.withProcedure b proof.prepared))

include found in
theorem checkedProcedure :
    checkedImport reg.linked (Static.poolId 0 slot) (Native.ProcedureSequence.prototype route) =
      some proof.lower := by
  rw [← proof.prototype]
  cases proof <;> exact reg.exported found

include found in
private theorem bind (run : Native.ProcedureSequence.Consumes (globalenv reg.linked)
    proof.lower proof.spec) :
    Native.ProcedureSequence.Links (globalenv reg.linked) empty_env slot proof.spec :=
  ⟨proof.lower,checkedImport_resolves reg.distinct
    (reg.checkedProcedure proof found) (PTree.gempty ..),run⟩

include reg found in
private theorem imports :
    proof.prepared.Links (programFindFunc p) :=
  reg.spec.linked _ (List.mem_of_getElem? found)

/-- The record consumer's three dependencies are recovered from this
registry, so additional registered definitions leave its proof reusable. -/
private theorem recordLinks {ctx} (deps : LeanC.RecordClient.Imports) (paid : LeanC.RecordClient.Publish ctx)
    (linked : (Procedure.Prepared.threaded (.record deps paid)).Links (programFindFunc p)) :
    Native.RecordClient.Links (globalenv reg.linked) empty_env
      (Traversal.search.lower deps.search) (MemoryWriter.move.lower deps.move)
      (MemoryWriter.fill.lower deps.fill) := by
  have search : programFindFunc p 1 = some (.withTraversal .search deps.search) :=
    linked _ (.head _)
  have move : programFindFunc p 4 = some (.withTransfer .move deps.move) :=
    linked _ (.tail _ (.head _))
  have fill : programFindFunc p 2 = some (.withTransfer .fill deps.fill) :=
    linked _ (.tail _ (.tail _ (.head _)))
  exact ⟨Traversal.search.lowering deps.search,MemoryWriter.move.lowering deps.move,
    MemoryWriter.fill.lowering deps.fill,
    Static.resolvesFunction reg.distinct (reg.atSlot search) rfl,
    Static.resolvesFunction reg.distinct (reg.atSlot move) rfl,
    Static.resolvesFunction reg.distinct (reg.atSlot fill) rfl⟩

include found in
/-- Resolve each call through the registry's exact source imports,
including two occurrences of a single slot. Every recursive call uses
the same global environment as the caller. -/
theorem consumes : Native.ProcedureSequence.Consumes (globalenv reg.linked)
    proof.lower proof.spec := by
  induction proof generalizing slot with
  | fill paid =>
    exact Native.ProcedureSequence.of_fill (MemoryWriter.fill.lowering paid)
  | record deps paid =>
    have links := reg.recordLinks deps paid (reg.imports _ found)
    intro h dn c start n ref w xs ids m ok s arg live known xi
    exact Native.ProcedureSequence.of_record
      ((Native.RecordClient.lowering paid.ready).2 links) ok s arg live known xi
  | @compose a b route left right pair _ paid ihLeft ihRight =>
    have resolved := reg.imports _ found
    have l : programFindFunc p pair.first.toNat = some (.withProcedure a left.prepared) :=
      resolved _ (.head _)
    have r : programFindFunc p pair.second.toNat = some (.withProcedure b right.prepared) :=
      resolved _ (.tail _ (.head _))
    intro h dn c start n ref w xs ids m ok s arg live known xi
    exact Native.ProcedureSequence.lowering pair
      (reg.bind left l (ihLeft l)) (reg.bind right r (ihRight r)) ok s arg live known xi

include found in
theorem links : Native.ProcedureSequence.Links (globalenv reg.linked) empty_env slot proof.spec :=
  reg.bind proof found (reg.consumes proof found)

include found in
/-- Select by required behavior while retaining the implementing
provider's native bounds and its actual source approval. -/
theorem consumesAs {required : LeanC.ProcedureSequence.Semantics}
    (sub : proof.semantics.Implements required) :
    Native.ProcedureSequence.Consumes (route := route) (globalenv reg.linked) proof.lower
      { proof.spec with op := required } :=
  Native.ProcedureSequence.Consumes.refines (reg.consumes proof found) (proof.source.symm ▸ sub)

end

variable (proof : b.Invocation .count)
    (found : programFindFunc p slot = some (.withProcedure b (.threaded proof)))

include found in
/-- A valid source heap suffices to obtain a callable target instance.
The registry supplies the full type check, memory witness and all links. -/
theorem procedureAt {h : CHeap scalarTarget} {dn c : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,dn⟩}
    {w : Contents} {xs : LibcScan.Bytes n}
    (ok : ValidContents h w) (s : LibcDifference.Slice w ref start xs) (arg : InRange .s32 c) :
    ∃ first m, Genv.init_mem (Static.image reg.linked) = some first ∧
      checkedImport reg.linked (Static.poolId 0 slot) Native.RecordClient.prototype = some proof.lower ∧
      let ids := frameBlock first.nextblock
      Realizes h ids m ∧ Agrees h w ids m ∧
      ∀ xi : ExternalCalls,
        Returns standard (costs proof.spec.time proof.spec.peak CResource.zero) n xi
          (globalenv reg.linked) (.Internal proof.lower)
          [ptrValue LibcBuffer.byte (ids ref.id) start,intValue .s32 c,intValue .u64 n] m
          (ProcedureFrame.Result ref start n ids m fun y len =>
            ∃ log, proof.semantics.runs ref start xs ⟨c,w,len,y,log⟩) := by
  obtain ⟨first,init⟩ := reg.memory
  obtain ⟨m,world,agree⟩ := (contents_iff (Volatile.symbols (globalenv reg.linked)) first).mp ok
  exact ⟨first,m,init,reg.checkedProcedure proof found,world,agree,
    reg.consumesAs proof found (required := proof.semantics) (fun run => run) ok s arg world agree⟩

/-- A concrete source execution determines the result and the final
contents of the registered function for every target execution.
The registry still has to supply the actual linked entry and memory. -/
def ReturnsResult {h : CHeap scalarTarget} {dn : Int}
    (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,dn⟩)
    (start n : Nat) (c : Int) (w y : Contents) (len : Nat) : Prop :=
  ∃ first m, Genv.init_mem (Static.image reg.linked) = some first ∧
    checkedImport reg.linked (Static.poolId 0 slot) Native.RecordClient.prototype = some proof.lower ∧
    let ids := frameBlock first.nextblock
    Realizes h ids m ∧ Agrees h w ids m ∧
    ∀ xi : ExternalCalls,
      Returns standard (costs proof.spec.time proof.spec.peak CResource.zero) n xi
        (globalenv reg.linked) (.Internal proof.lower)
        [ptrValue LibcBuffer.byte (ids ref.id) start,intValue .s32 c,intValue .u64 n] m
        (ProcedureFrame.Result ref start n ids m fun z result => z = y ∧ result = len)

include found in
theorem procedureAtRun {h : CHeap scalarTarget} {dn c : Int} {start n len : Nat}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,dn⟩}
    {w y : Contents} {xs : LibcScan.Bytes n}
    (witness : ∃ log, proof.semantics.runs ref start xs ⟨c,w,len,y,log⟩) :
    reg.ReturnsResult proof (slot := slot) ref start n c w y len := by
  obtain ⟨_,actual⟩ := witness
  obtain ⟨ok,s,arg⟩ := (proof.semantics.safe actual).pre
  obtain ⟨first,m,init,typed,world,agree,exec⟩ := reg.procedureAt proof found ok s arg
  refine ⟨first,m,init,typed,world,agree,?_⟩
  intro xi k hk
  apply Total.weaken (exec xi k hk)
  rintro _ _ ⟨⟨v,after,last,trace,live,frame,z,res,seen,⟨_,run⟩,value⟩,cap⟩
  have eq := proof.deterministic ref start xs _ _ run actual rfl rfl
  exact ⟨⟨v,after,last,trace,live,frame,z,res,seen,
    ⟨congrArg Contracts.Run.final eq,congrArg Contracts.Run.result eq⟩,value⟩,cap⟩

end LeanC.CProgram.LibraryRegistry
