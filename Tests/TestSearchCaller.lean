import Tests.TestSearchSource
import LeanC.Contract.SearchRead
import Tests.TestSearchBudget
import Tests.TestSearchLowering

namespace Tests.SearchCaller

open LeanC LeanC.Contracts LeanC.LibcScan LeanC.Native.Heap
open Tests.LibcRegister Tests.CountedSubstitution Tests.SearchBudget

variable {h : CHeap scalarTarget} {w : Contents} {count needle : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩} {xs : Bytes n}
    {frame : Arguments.Frame} {time space cap : Nat}
    {ok : ValidContents h w} {a : LibcDifference.Slice w ref start xs}

open LeanC.Native LeanC.Native.Resource LeanC.Native.Parameters LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- The two output slots have different types. -/
def destination : CVarRef (ScopedDraft (LibcRegistry.callerScope compareLib ++
    [Traversal.VoidPtr,CInt32Type])) CInt32Type := ⟨6,rfl⟩

/-- Produce a matching heap and argument environment. Each source run
predicts the assigned value for every execution of this linked statement.
The source coverage proof supplies such a run even at length zero. -/
theorem Checked.deliver (c : Checked ok a frame needle time space cap) :
    ∃ initial m le, Genv.init_mem (Static.image ArgumentLowering.image) = some initial ∧
      let ids := frameBlock initial.nextblock
      Realizes h ids m ∧ Agrees h w ids m ∧
      SavedArguments.Matches (LibcRegistry.callerScope compareLib) frame ids le ∧
      ∀ r, Contracts.GuardedRead.runs w ref start xs needle slot r →
      ∀ (xi : ExternalCalls) (caller : function) (k : cont),
      Resource.Executes Resource.standard SearchLowering.cost n xi (globalenv ArgumentLowering.image)
        caller k empty_env le m (SearchLowering.code (tempId slot.toNat) (tempId destination.toNat))
        (fun tr out after => tr = E0 ∧ ∃ v,
          out = PTree.set (tempId destination.toNat) (intValue .s32 r.result) (PTree.set (tempId slot.toNat) v le) ∧
          LibcClient.result ref xs ids start needle m tr v after) := by
  obtain ⟨initial,init,realize⟩ := LibcRegister.covered LibcFunction.ready LibcDifference.ready
  obtain ⟨m,world,agree⟩ := realize ok
  obtain ⟨le,env⟩ := SavedArguments.matches_exists (LibcRegistry.callerScope compareLib)
    frame (frameBlock initial.nextblock)
  refine ⟨initial,m,le,init,world,agree,env,?_⟩
  intro r run xi caller k
  have eq : r.result = Contracts.GuardedRead.value xs r.initial := (c.source.ensures r run).1
  rw [eq,show r.initial = needle from c.source.allowed r run]
  exact SearchLowering.search ok a c.invocation env world agree (PTree.gempty _ _) xi caller k _ _

end Tests.SearchCaller
