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

def code (p dst : ident) :=
  statement.Ssequence
    (callCode (some p) (key searchSite) (LibcFunction.params.map Prod.snd) voidPtr
      (LibcRegistry.args compareLib))
    (LeanC.Native.GuardedRead.code p dst)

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
  apply Resource.Executes.seq (standard_tick _)
    (ArgumentLowering.search ok a use env world agree visible xi caller
      (.Kseq (LeanC.Native.GuardedRead.code p dst) k) p)
  rintro tr _ after ⟨v,rfl,result⟩
  refine LeanC.Native.GuardedRead.executes (isNull := (memchr xs needle).isNone)
    (x := convertInt .u8 needle) (PTree.gss _ _ _) ?_ ?_ ?_
  · exact fun miss => result.2.2.2.1.mpr (Option.isNone_iff_eq_none.mp miss)
  · intro hit
    have found : memchr xs needle ≠ none := fun eq => by rw [eq] at hit; contradiction
    obtain ⟨i,eq⟩ := Option.ne_none_iff_exists'.mp found
    have live := world.unchanged result.2.2.1
    have index := a.1
    refine ⟨ids ref.id,start+i.val,?_,live.weak_valid ref (by omega),?_,convert_range .u8 _⟩
    · rw [result.2.1,eq]
      rfl
    · exact result.2.2.2.2 (fun null => found (result.2.2.2.1.mp null))
  · have silent := result.1
    subst tr
    exact ⟨rfl,v,by unfold Contracts.GuardedRead.value; cases memchr xs needle <;> rfl,result⟩

end Tests.SearchLowering
