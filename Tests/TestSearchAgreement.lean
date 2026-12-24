import Tests.TestLocalSearch
import Tests.TestSearchCaller

/-! Both clients use the same source call and Clight binding. The common
observation is the assigned I32 and silence. The Lean evaluator separately
reports the offsets read by the consumer. -/
namespace Tests.LocalSearch
open LeanC LeanC.Contracts LeanC.LibcScan LeanC.Native.Heap
open Tests.LibcRegister Tests.CountedSubstitution Tests.SearchBudget
open LeanC.Native LeanC.Native.Resource LeanC.Native.Parameters LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Memory
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {n start time space cap : Nat} {h : CHeap scalarTarget} {count needle : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩} {xs : Bytes n} {w : Contents}
    {frame : Arguments.Frame} {ok : ValidContents h w} {a : LibcDifference.Slice w ref start xs}

abbrev saved := tempId slot.toNat
abbrev dst := tempId SearchCaller.destination.toNat

theorem Checked.preserves (c : Checked ok a frame needle time space cap) :
    ∃ initial m le, Genv.init_mem (Static.image ArgumentLowering.image) = some initial ∧
      let ids := frameBlock initial.nextblock
      Realizes h ids m ∧ Agrees h w ids m ∧ SavedArguments.Matches slots frame ids le ∧
      ∀ (xi : ExternalCalls) (caller : function) (k : cont),
        LocalLowering.Agrees ((eval w ref start xs needle).map Prod.fst) dst SearchLowering.cost
          n xi (globalenv ArgumentLowering.image) caller k empty_env le m
          (SearchLowering.code saved dst) := by
  obtain ⟨initial,m,le,init,world,agree,matched,execute⟩ := c.block.deliver
  obtain ⟨visits,_,run⟩ := c.block.observation
  have value := c.eval_iff.mpr ⟨visits,run⟩
  refine ⟨initial,m,le,init,world,agree,matched,fun xi caller k => ?_⟩
  apply LocalLowering.agrees (congrArg (Option.map Prod.fst) value) (execute _ run xi caller k)
  rintro tr out after ⟨silent,v,rfl,_⟩
  exact ⟨silent,PTree.gss ..⟩

def testCost := sequenceCost standard pureCosts
  (invocationCost standard pureCosts LibcClient.calleeCost) pureCosts

def testCode := SearchLowering.withResult saved (.Sset dst (Native.GuardedRead.test saved))

theorem null_preserves (u : SearchUse ok a frame needle) :
    ∃ initial m le, Genv.init_mem (Static.image ArgumentLowering.image) = some initial ∧
      let ids := frameBlock initial.nextblock
      Realizes h ids m ∧ Agrees h w ids m ∧ SavedArguments.Matches slots frame ids le ∧
      ∀ (xi : ExternalCalls) (caller : function) (k : cont),
        LocalLowering.Agrees (some (nullEval xs needle)) dst testCost n xi
          (globalenv ArgumentLowering.image) caller k empty_env le m testCode := by
  obtain ⟨initial,init,realize⟩ := LibcRegister.covered LibcFunction.ready LibcDifference.ready
  obtain ⟨m,world,agree⟩ := realize ok
  obtain ⟨le,env⟩ := SavedArguments.matches_exists slots frame (frameBlock initial.nextblock)
  refine ⟨initial,m,le,init,world,agree,env,fun xi caller k => ?_⟩
  apply LocalLowering.agrees rfl (SearchLowering.applyConsumer ok a u env world agree
    (PTree.gempty _ _) xi caller k saved dst (SearchLowering.nullConsumer saved dst _ _))
  rintro tr out after ⟨silent,v,rfl,_⟩
  exact ⟨silent,PTree.gss ..⟩

end Tests.LocalSearch
