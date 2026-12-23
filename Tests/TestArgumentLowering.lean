import LeanC.Contract.Counted
import Tests.TestArgumentBinding

/-! A verified invocation supplies its argument values to the linked
Clight call. The caller supplies one consistent environment for all
operands, with the same block map and memory used by the slice proof. -/
namespace Tests.ArgumentLowering

open LeanC LeanC.Contracts LeanC.Contracts.Counted LeanC.LibcScan
open LeanC.Native LeanC.Native.Resource LeanC.Native.Parameters LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Heap
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open Tests.LibcRegister

variable {n start : Nat} {h : CHeap scalarTarget} {count : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩} {xs : Bytes n}
    {ids : Blocks} {m : mem} {e : env} {le : temp_env}
    {w : Contents} {frame : LeanC.Contracts.Arguments.Frame}

/-- A search reads just one slice of the agreed contents. -/
private theorem slice_agrees (a : LibcDifference.Slice w ref start xs)
    (agree : Agrees h w ids m) : Agrees h (LibcBuffer.contents ref xs start) ids m := by
  intro d size r i z known
  apply agree r i
  unfold LibcBuffer.contents at known
  split at known
  · rename_i inside
    have atIndex := a.2 ⟨i.val - start,inside.2.2⟩
    rw [inside.1]
    simp only [Nat.add_sub_of_le inside.2.1] at atIndex
    exact atIndex.trans known
  · contradiction

abbrev image := linked LibcFunction.ready LibcDifference.ready

theorem search {needle : Int} (ok : ValidContents h w) (a : LibcDifference.Slice w ref start xs)
    {required : Contract Unit (Option (Fin n × Unit)) Int Empty (List Nat)}
    (use : VerifiedInvocation declarations searchSite (Source.search ok a) required
      frame needle (ScopedDraft.empty (LibcRegistry.callerScope compareLib)) searchCall
      (8+10*n) 4 LibcLimits.loads Examples.CopyIndex.countLaw ⟨n+1⟩)
    (env : SavedArguments.Matches (LibcRegistry.callerScope compareLib) frame ids le)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (visible : PTree.get (key searchSite) e = none)
    (xi : ExternalCalls) (caller : function) (k : cont) (dst : ident) :
    Resource.Executes standard (invocationCost standard pureCosts LibcClient.calleeCost)
      n xi (globalenv image) caller k e le m
      (callCode (some dst) (key searchSite) (LibcFunction.params.map Prod.snd) voidPtr
        (LibcRegistry.args compareLib))
      (fun tr out after => ∃ v, out = PTree.set dst v le ∧
        LibcClient.result ref xs ids start needle m tr v after) := by
  have args : Contracts.Arguments.Search frame searchCall ref start needle n := use.arguments
  exact (LibcRegister.search LibcFunction.ready LibcDifference.ready a.1 (a.range ok)
    args.needle world (slice_agrees a agree) visible (env.search args) xi caller k dst).2.2.2

theorem compare {count' : Int} {other : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count'⟩}
    {off : Nat} {ys : Bytes n} (ok : ValidContents h w)
    (a : LibcDifference.Slice w ref start xs) (b : LibcDifference.Slice w other off ys)
    {required : Contract Unit (Option (Fin n × Int)) Unit Empty (List Nat)}
    (use : VerifiedInvocation declarations compareSite (Source.compare ok a b) required
      frame () (ScopedDraft.empty compareScope) compareCall (8+12*n) 5
      LibcLimits.loads Examples.CopyIndex.countLaw ⟨n*2+1⟩)
    (env : SavedArguments.Matches compareScope frame ids le)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (visible : PTree.get (key compareSite) e = none)
    (xi : ExternalCalls) (caller : function) (k : cont) (dst : ident) :
    Resource.Executes standard (invocationCost standard pureCosts LibcMemcmp.calleeCost)
      n xi (globalenv image) caller k e le m
      (callCode (some dst) (key compareSite) (LibcMemcmp.params.map Prod.snd) (intType .s32) compareArgs)
      (fun tr out after => ∃ v, out = PTree.set dst v le ∧ LibcMemcmp.result xs ys m tr v after) := by
  have args : Contracts.Arguments.Compare frame compareCall ref start other off n := use.arguments
  exact (LibcRegister.compare LibcFunction.ready LibcDifference.ready ok a b world agree visible
    (env.compare args) xi caller k dst).2.2.2

open Tests.ArgumentBinding LeanC.Native.SavedArguments

/-- A second live allocation contains the very same bytes. It cannot
replace the actual pointer, even with the same needle and count. -/
theorem excludes_twin (world : Realizes heap ids m) :
    ∃ le, SavedArguments.Matches (LibcRegistry.callerScope compareLib)
        (ArgumentBinding.frame 0 2) ids le ∧
      saved le (LibcRegistry.vars compareLib) (LibcFunction.arguments (ids original.id) 0 2 7) ∧
      ¬ saved le (LibcRegistry.vars compareLib) (LibcFunction.arguments (ids twin.id) 0 2 7) := by
  obtain ⟨le,env⟩ := matches_exists (LibcRegistry.callerScope compareLib)
    (ArgumentBinding.frame 0 2) ids
  refine ⟨le,env,env.search bound,fun other => ?_⟩
  exact (by decide : original.id ≠ twin.id)
    ((env.pointer_iff (other := twin) (off := 0) bound.1 world (by decide)).mp
      ⟨Traversal.ConstVoidPtr,2,rfl,other.1⟩).1

/-- The second pointer of a comparison keeps its offset even when the
first pointer selects the same allocation and the slices overlap. -/
theorem excludes_shift (world : Realizes heap ids m) :
    ∃ le, SavedArguments.Matches compareScope pair ids le ∧
      saved le compareVars (LibcMemcmp.arguments (ids original.id) (ids original.id) 0 1 2) ∧
      ¬ saved le compareVars (LibcMemcmp.arguments (ids original.id) (ids original.id) 0 0 2) := by
  obtain ⟨le,env⟩ := matches_exists compareScope pair ids
  refine ⟨le,env,env.compare overlap,fun other => ?_⟩
  exact (by decide : 1 ≠ 0)
    ((env.pointer_iff (other := original) (off := 0) overlap.2.1 world (by decide)).mp
      ⟨Traversal.ConstVoidPtr,3,rfl,other.2.1⟩).2

open CompCert4Lean.Common.Globalenvs

/-- The linked image admits the three live allocations simultaneously.
The very environment that rejects the copy also executes the search. -/
theorem realized_search (xi : ExternalCalls) (caller : function) (k : cont) (dst : ident) :
    ∃ initial m le, Genv.init_mem (Static.image image) = some initial ∧
      let ids := frameBlock initial.nextblock
      Realizes heap ids m ∧ Agrees heap data ids m ∧
      SavedArguments.Matches (LibcRegistry.callerScope compareLib) (ArgumentBinding.frame 0 2) ids le ∧
      ¬ saved le (LibcRegistry.vars compareLib) (LibcFunction.arguments (ids twin.id) 0 2 7) ∧
      Resource.Executes standard (invocationCost standard pureCosts LibcClient.calleeCost)
        2 xi (globalenv image) caller k empty_env le m
        (callCode (some dst) (key searchSite) (LibcFunction.params.map Prod.snd) voidPtr
          (LibcRegistry.args compareLib))
        (fun tr out after => ∃ v, out = PTree.set dst v le ∧
          LibcClient.result original front ids 0 7 m tr v after) := by
  obtain ⟨initial,init,realize⟩ := LibcRegister.covered LibcFunction.ready LibcDifference.ready
  obtain ⟨m,world,agree⟩ := realize valid
  obtain ⟨le,env,_,reject⟩ := excludes_twin world
  exact ⟨initial,m,le,init,world,agree,env,reject,
    search valid frontSlice search_admission.1 env world agree (PTree.gempty _ _) xi caller k dst⟩

end Tests.ArgumentLowering
