import Tests.TestRegisteredComposition
import LeanC.Native.LibraryBinding

/-! Exercise the registered two-call function from an initialized library.
The second hit would yield 3 if it had overwritten the first pointer. -/
namespace Tests.RegisteredComposition
open LeanC LeanC.Native LeanC.Native.Heap LeanC.Native.Resource LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel
open Tests.LibcRegister Tests.ArgumentBinding
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

theorem library : program.LibraryRegistry := by
  refine ⟨registered,?_,rfl,?_⟩
  · intro f member
    change f ∈ [compareDecl,searchDecl,definition] at member
    simp only [List.mem_cons,List.not_mem_nil,or_false] at member
    rcases member with rfl | rfl | rfl <;> exact True.intro
  · intro m member
    change m ∈ [⟨[compareDecl],[]⟩,⟨[searchDecl],[]⟩,⟨[definition],[]⟩] at member
    simp only [List.mem_cons,List.not_mem_nil,or_false] at member
    rcases member with rfl | rfl | rfl <;> rfl

theorem targetCost :
    block.cost = Resource.costs ⟨fun n => 6*(n+(n+1))+29⟩ ⟨fun _ => 40⟩ CResource.zero := by
  have eq : (fun n : Nat => 6*n+7+(6*(n+1)+7+3+4)+8) =
      (fun n => 6*(n+(n+1))+29) := by funext n; omega
  rw [← eq]
  rfl

theorem linkedEntry {n start : Nat} {xs : Nat → Int} {h : CHeap scalarTarget}
    {count x : Int} {w : Contents} {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
    (ok : ValidContents h w)
    (full : LibcDifference.Slice w ref start (LocalBinding.Pointer.take xs (n+1)))
    (arg : InRange .s32 x) :
    let p := library.linked
    ∃ first m fn, Genv.init_mem (Static.image p) = some first ∧
      checkedImport p (Static.poolId 0 2) LocalBinding.Pointer.prototype = some fn ∧
      let ids := frameBlock first.nextblock
      Realizes h ids m ∧ Agrees h w ids m ∧
      ∃ log, block.runs w ref start xs n x ⟨(),w,block.answer xs n x,w,log⟩ ∧
        (block.spec w ref start xs n x).history ⟨(),w,block.answer xs n x,w,log⟩ ∧
        ∀ xi : ExternalCalls, Returns standard block.cost n xi (globalenv p) (.Internal fn)
          (LibcFunction.arguments (ids ref.id) start n x) m
          (SearchBinding.result m (block.answer xs n x)) := by
  have length : block.checked.extent n = n+1 := Nat.max_eq_left (Nat.le_succ _)
  obtain ⟨_,first,m,fn,init,exported,_,world,agree,log,run,hist,returns⟩ :=
    library.continuedAt block ready found (n := n) (data := xs) (ref := ref)
      (start := start) ok (by rw [length]; exact full) arg safe
  refine ⟨first,m,fn,init,exported,world,agree,log,run,hist,?_⟩
  intro xi k call
  apply Total.weaken (returns xi k call)
  rintro path last ⟨⟨v,final,step,quiet,result,_,_,frame⟩,paid⟩
  refine ⟨⟨_,_,step,quiet,result,Mem.unchanged_on_implies _ _ _ _ frame ?_⟩,paid⟩
  exact fun _ _ old _ => ⟨old,fun _ bad => nomatch bad⟩

theorem firstByte :
    let p := library.linked
    ∃ first m fn, Genv.init_mem (Static.image p) = some first ∧
      checkedImport p (Static.poolId 0 2) LocalBinding.Pointer.prototype = some fn ∧
      let ids := frameBlock first.nextblock
      Agrees heap data ids m ∧
      ∀ xi : ExternalCalls, Returns standard block.cost 1 xi (globalenv p) (.Internal fn)
        (LibcFunction.arguments (ids original.id) 0 1 7) m (SearchBinding.result m 7) := by
  obtain ⟨first,m,fn,init,exported,_,agree,_,_,_,returns⟩ :=
    linkedEntry (n := 1) (xs := bytes) valid frontSlice (by decide : InRange .s32 7)
  rw [preserved] at returns
  exact ⟨first,m,fn,init,exported,agree,returns⟩

end Tests.RegisteredComposition
