import LeanC.Native.ResizeStatement
import LeanC.Native.AllocationBranch

namespace LeanC.Native.Heap
open LeanC.Native.Resource LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Memtype CompCert4Lean.Common.Memdata
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Events
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (memory_chunk Mptr ident)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Integers CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace Resize

variable {h h' : CHeap scalarTarget} {ids : Blocks} {contents : Contents} {m acquired changed after : mem}
    {prev d : ScalarDecl} {old count : Int} {reply : CAllocatorReply}
    {ref : CDynamicMemoryBlock h' ⟨d,count⟩}
    {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    {xi : ExternalCalls} {ge : genv} {fn : function} {k : cont} {e : env} {le : temp_env}
    {slot toId fromId allocId freeId : ident}

variable {sz : CIntSize} {sg : Bool} {g : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {p : Control g} {guard : IntegerBindings} {test : Int} {tests : Nat}
    {take move drop : RStore ctx.rs}

/-- The guard is evaluated before either size expression. A rejected
resize leaves the original generation, its contents and all aliases intact. -/
def requested {original : CDynamicMemoryBlock h ⟨prev,old⟩}
    (outcome : CAllocationResult (.resize original) ⟨d,count⟩ reply h')
    (ids : Blocks) (contents : Contents) (m : mem) (slot toId : ident) (le : temp_env) : Post :=
  fun tr le' after =>
    (∃ ref, outcome.block? = some ref ∧ post ids contents m original ref le slot toId tr le' after) ∨
    (outcome.block? = none ∧ h' = h ∧ tr = E0 ∧ le' = le ∧ after = m ∧
      Realizes h' ids after ∧ Agrees h' contents ids after)

theorem request [SupportsPure extras ctx.store]
    [Supports (callHistory .EF_malloc) extras take] [Supports Copy.history extras move]
    [Supports (callHistory .EF_free) extras drop]
    {I : Type u} {bindings : I → IntegerBindings} {a b : IntegerDecl}
    {oldValue countValue : I → Int}
    (i : I) (x : CheckedInteger (ScopedDraft scope) bindings a oldValue)
    (y : CheckedInteger (ScopedDraft scope) bindings b countValue)
    (original : CDynamicMemoryBlock h ⟨prev,oldValue i⟩)
    (world : Realizes h ids m) (agree : Agrees h contents ids m)
    (outcome : CAllocationResult (.resize original) ⟨d,countValue i⟩ reply h')
    (run : Control.EvalIn guard p test tests) (start : IntegerMatches guard le)
    (decision : test ≠ 0 ↔ ∃ ref, outcome.block? = some ref)
    (fresh : Control.FreshFor toId (bindings i))
    (distinct : fromId ≠ toId) (srcFresh : fromId ≠ slot) (dstFresh : toId ≠ slot)
    (ready : test ≠ 0 → IntegerMatches (bindings i) le ∧
      Linked ge e allocId .EF_malloc [intType .u64] voidPtr ∧
      Linked ge e freeId .EF_free [voidPtr] .Tvoid ∧
      PTree.get fromId le = some (.Vptr (ids original.id) Ptrofs.zero))
    (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) (offset d (countValue i).toNat)) :
    Executes (required extras) (withExtras (branchBounds p bounds skipBounds)
      (branchExtras extras ctx.store (extra extras ctx.store take move drop) ctx.store))
      (offset d (countValue i).toNat) xi ge fn k e le m
      (branchCode p (code allocId freeId slot toId fromId prev d
        (certifyInteger x).val (certifyInteger y).val) .Sskip)
      (requested outcome ids contents m slot toId le) := by
  apply Executes.branch (guardCost := ctx.store) (noCost := ctx.store) run start
  · intro granted
    obtain ⟨ref,grant⟩ := decision.mp granted
    obtain ⟨init,mallocLink,freeLink,ptr⟩ := ready granted
    have kept : IntegerMatches (bindings i) (allocatedTemps le toId m) :=
      fun j kind z found => (PTree.gso _ _ (fresh j kind z found)).trans (init j kind z found)
    have cx := (certifyInteger x).property
    have cy := (certifyInteger y).property
    obtain ⟨rx,_,oldArg⟩ := cx.evaluate i
    obtain ⟨ry,_,newArg⟩ := cy.evaluate i
    apply Total.weaken (execute (take := take) (move := move) (drop := drop)
      (ctx := ctx) (extras := extras) original world agree outcome grant mallocLink freeLink ptr
      distinct srcFresh dstFresh cx.type_correct cy.type_correct rx ry (newArg init ge e m)
      (fun acquired => ⟨oldArg kept ge e acquired,newArg kept ge e acquired⟩) tick)
    rintro xs last ⟨⟨le',after,eq,result⟩,cost⟩
    exact ⟨⟨le',after,eq,.inl ⟨ref,grant,result⟩⟩,cost⟩
  · intro off
    have absent : outcome.block? = none := by
      cases eq : outcome.block? with
      | none => rfl
      | some ref => exact (decision.mpr ⟨ref,eq⟩ off).elim
    have same := outcome.unchanged_of_no_block absent
    exact Executes.skip (.inr ⟨absent,same,rfl,rfl,rfl,world.no_block outcome absent,
      by rw [same]; exact agree⟩)

end Resize
end LeanC.Native.Heap
