import Tests.TestLocalLowering
import LeanC.Native.GuardedRead
import LeanC.Contract.SearchRead
import Tests.TestArgumentLowering

/-! Consume a linked search exactly once. The return register and the
post-call memory provide both the condition and the selected byte. -/
namespace Tests.SearchLowering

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

abbrev withArguments := Native.SearchBinding.withArguments searchSite.slot

def withResult := withArguments (LibcRegistry.args compareLib)

def code (p dst : ident) := withResult p (LeanC.Native.GuardedRead.code p dst)

def cost := sequenceCost standard pureCosts
  (invocationCost standard pureCosts LibcClient.calleeCost) LeanC.Native.GuardedRead.cost

/-- Bound on Clight transitions and accessible bytes for the sequence,
separate from the source work and scratch limits. -/
theorem target_bounds (n : Nat) :
    (cost.get .head).val n = 6*n+13 ∧
    (cost.get (.tail .head)).peak.val n = 20 ∧
    (cost.get (.tail .head)).retained.val n = 0 := by
  refine ⟨?_,rfl,rfl⟩
  change 1 + ((1 + ((6*n+7) + 1)) + (1 + 2)) = _
  omega

open CompCert4Lean.Common.Events (E0)
export LeanC.Native.SearchBinding (Consumer nullConsumer readConsumer consumeResult)

theorem applyConsumer {needle : Int} (ok : ValidContents h w) (a : LibcDifference.Slice w ref start xs)
    {required : Contract Unit (Option (Fin n × Unit)) Int Empty (List Nat)}
    (use : VerifiedInvocation declarations searchSite (Source.search ok a) required
      frame needle (ScopedDraft.empty (LibcRegistry.callerScope compareLib)) searchCall
      (8+10*n) 4 LibcLimits.loads Examples.CopyIndex.countLaw ⟨n+1⟩)
    (env : SavedArguments.Matches (LibcRegistry.callerScope compareLib) frame ids le)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (visible : PTree.get (key searchSite) e = none)
    (xi : ExternalCalls) (caller : function) (k : cont) (p dst : ident)
    {answer : Int} {next : statement} {bound : RStore [StepCost,Storage]}
    (consume : Consumer p dst (memchr xs needle).isNone (convertInt .u8 needle) answer next bound) :
    Resource.Executes standard (sequenceCost standard pureCosts
        (invocationCost standard pureCosts LibcClient.calleeCost) bound) n xi (globalenv ArgumentLowering.image) caller k e le m
      (withResult p next)
      (fun tr out after => tr = E0 ∧ ∃ v,
        out = PTree.set dst (intValue .s32 answer)
          (PTree.set p v le) ∧ LibcClient.result ref xs ids start needle m tr v after) := by
  exact consumeResult searchSite.slot a world consume
    (ArgumentLowering.search ok a use env world agree visible xi caller
      (.Kseq next k) p)

theorem search {needle : Int} (ok : ValidContents h w) (a : LibcDifference.Slice w ref start xs)
    {required : Contract Unit (Option (Fin n × Unit)) Int Empty (List Nat)}
    (use : VerifiedInvocation declarations searchSite (Source.search ok a) required
      frame needle (ScopedDraft.empty (LibcRegistry.callerScope compareLib)) searchCall
      (8+10*n) 4 LibcLimits.loads Examples.CopyIndex.countLaw ⟨n+1⟩)
    (env : SavedArguments.Matches (LibcRegistry.callerScope compareLib) frame ids le)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (visible : PTree.get (key searchSite) e = none)
    (xi : ExternalCalls) (caller : function) (k : cont) (p dst : ident) :
    Resource.Executes standard cost n xi (globalenv ArgumentLowering.image) caller k e le m
      (code p dst)
      (fun tr out after => tr = E0 ∧ ∃ v,
        out = PTree.set dst (intValue .s32 (Contracts.GuardedRead.value xs needle))
          (PTree.set p v le) ∧ LibcClient.result ref xs ids start needle m tr v after) := by
  exact applyConsumer ok a use env world agree visible xi caller k p dst
    (readConsumer p dst xs needle)

end Tests.SearchLowering
