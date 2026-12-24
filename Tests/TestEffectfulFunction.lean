import Tests.TestEffectfulComposition
import LeanC.Native.LibraryBinding

/-! Both providers and the caller come from the same initialized library.
Checking the returned byte alone would miss a dropped store. -/
namespace Tests.EffectfulComposition
open LeanC LeanC.Native LeanC.Native.Heap LeanC.Native.Resource LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel
open Tests.LibcRegister Tests.ArgumentBinding
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

theorem libraryFor (choice : WriteThrough.Selection byte) (pre : choice.domain 9)
    (paid : (usingProvider choice pre).Prepared ctx)
    (spec : ProgramMeetsSpec ((declarations.addFunction (.withWriter choice.body)).addFunction
      (.withBinding _ (.continued (usingProvider choice pre) paid)))) :
    CProgram.LibraryRegistry ((declarations.addFunction (.withWriter choice.body)).addFunction
      (.withBinding _ (.continued (usingProvider choice pre) paid))) := by
  let writer : CFunc.{0} := .withWriter choice.body
  let definition : CFunc.{0} := .withBinding _ (.continued (usingProvider choice pre) paid)
  refine ⟨spec,?_,rfl,?_⟩
  · intro f member
    change f ∈ [compareDecl,searchDecl,writer,definition] at member
    simp only [List.mem_cons,List.not_mem_nil,or_false] at member
    rcases member with rfl | rfl | rfl | rfl <;> exact True.intro
  · intro m member
    change m ∈ [⟨[compareDecl],[]⟩,⟨[searchDecl],[]⟩,⟨[writer],[]⟩,⟨[definition],[]⟩] at member
    simp only [List.mem_cons,List.not_mem_nil,or_false] at member
    rcases member with rfl | rfl | rfl | rfl <;> rfl

theorem library : program.LibraryRegistry :=
  libraryFor (WriteThrough.direct byte) trivial ready registered

theorem targetCost :
    client.cost = Resource.costs ⟨fun n => 18*n+49⟩ ⟨fun _ => 40⟩ CResource.zero := by
  have eq : (fun n : Nat => 6*n+7+(6*n+7+(5+(6*n+7+3+4)+4)+4)+8) =
      (fun n => 18*n+49) := by funext n; omega
  rw [← eq]
  rfl

def Observed {p : CProgram.{0}} (lib : p.LibraryRegistry) : Prop :=
    let p := lib.linked
    ∃ first m fn, Genv.init_mem (Static.image p) = some first ∧
      checkedImport p (Static.poolId 0 3) LocalBinding.Pointer.prototype = some fn ∧
      let ids := frameBlock first.nextblock
      Realizes heap ids m ∧ Agrees heap data ids m ∧
      ∀ xi : ExternalCalls, Returns standard client.cost 2 xi (globalenv p) (.Internal fn)
        (LibcFunction.arguments (ids original.id) 0 2 7) m
        (fun tr v after => tr = [] ∧ v = intValue .s32 7 ∧
          Realizes heap ids after ∧
          Heap.Initialized ids after original ⟨0,by decide⟩ 7 ∧
          Heap.Initialized ids after original ⟨1,by decide⟩ 9)

/-- One observation proof for every accepted implementation, even
when the provider expression differs between the linked images. -/
theorem linkedWith {p : CProgram.{0}} (lib : p.LibraryRegistry)
    (choice : WriteThrough.Selection byte) (pre : choice.domain 9)
    (paid : (usingProvider choice pre).Prepared ctx)
    (lookup : programFindFunc p 3 =
      some (.withBinding _ (.continued (usingProvider choice pre) paid))) :
    Observed lib := by
  obtain ⟨_,first,m,fn,init,exported,_,world,agree,_,_,_,returns⟩ :=
    lib.continuedAt (usingProvider choice pre) paid lookup (n := 2) (data := bytes)
      valid frontSlice (by decide : InRange .s32 7) safe
  refine ⟨first,m,fn,init,exported,world,agree,?_⟩
  intro xi k call
  apply Total.weaken (returns xi k call)
  rintro path last ⟨⟨v,after,step,quiet,result,live,matchesHeap,_⟩,paid⟩
  change v = intValue .s32 (client.answer bytes 2 7) at result
  rw [observed.1] at result
  refine ⟨⟨_,_,step,quiet,result,live,matchesHeap original _ ?_,matchesHeap original _ observed.2.2⟩,paid⟩
  change client.final data original.id 0 bytes 2 7 original.id 0 = some 7
  unfold LocalBinding.Pointer.Block.final
  rw [changes]
  rfl

theorem linked : Observed library :=
  linkedWith library (WriteThrough.direct byte) trivial ready found

end Tests.EffectfulComposition
