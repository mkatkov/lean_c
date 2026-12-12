import Examples.SourcePackedCall
import LeanC.Native.PackedCall

namespace Examples.PackedCall
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel
open LeanC.Native LeanC.Native.Aggregate LeanC.Native.Resource
open Examples.NativeComposite Examples.NativeUpdates Examples.MemberCall
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def size (_ : Input) := 80
def direct := writeReady.storeReload size .nil plain
def delivered := update.storeReload size .nil checked

def targetBlock := (IntegerCall.initial negate (tempId (slots.length+1)) selectedField.layouts).nextblock
def assignment := update.assign size .nil (fun _ => targetBlock)

theorem costs (n : Nat) :
    assignment.steps.val n = 10 ∧ assignment.space.peak.val n = 1 ∧
      assignment.space.retained.val n = 0 := ⟨rfl,rfl,rfl⟩

/-- The low five bits hold the converted result. The rest of the
two-byte carrier at offset ten keeps its prior contents. -/
theorem run (i : Input) :
    let slice := FieldRead.sliceRead .u16 5
    let next := Packed.replace 0 5 (carrierBefore i) (-low i)
    ∃ ge e le m,
      Mem.load (readChunk slice) m targetBlock (zOfInt 10) =
        some (carrier slice (carrierBefore i)) ∧
      ∀ (xi : ExternalCalls) (fn : function) (k : cont),
        let beginAt := state.State fn delivered.val k e le m
        Total xi ge beginAt fun xs last =>
          (∃ prepared after output,
            Mem.unchanged_on (fun b _ => Mem.valid_block m b) m prepared ∧
            Mem.store (readChunk slice) prepared targetBlock (zOfInt 10) (carrier slice next) = some after ∧
            Mem.load (readChunk slice) after targetBlock (zOfInt 10) = some (carrier slice next) ∧
            last = .State fn .Sskip k e output after ∧
            (PTree.get (tempId slots.length) output).bind (readBack (resultOfRead slice)) = some (answer i)) ∧
          Budget beginAt xs last 13 1 0 ∧ events xs = E0 := by
  intro slice next
  obtain ⟨_,ge,e,le,m,pre⟩ := delivered.property.2.1.initialized i
  obtain ⟨off,bf,init,writable⟩ := pre.2
  have point := selectedField.located init.2.2.2.1
  obtain ⟨rfl,_⟩ := Prod.mk.inj (Option.some.inj (point.symm.trans measured.2))
  have coord := Option.some.inj (selectedField.point_eq.symm.trans measured.2)
  refine ⟨ge,e,le,m,init.2.2.2.2,?_⟩
  intro xi fn k beginAt
  apply Total.weaken (delivered.property.2.2.2.2.2 i xi ge fn k e le m pre)
  rintro xs last ⟨⟨out,after,eq,t,u,mid,written,tr,store,read⟩,time,space,_⟩
  obtain ⟨_,_,_,prepared,rfl,called,put⟩ := store
  obtain ⟨⟨rfl,same,_⟩,_⟩ := called
  have ready := (FieldAccess.preserveCarrier (field := selectedField) init writable same).1
  have final := FieldAccess.initialized_after (field := selectedField) ready put
  obtain ⟨rfl,rfl,_ ,_,_,back⟩ := read
  rw [coord] at final
  refine ⟨⟨prepared,_,out,same,final.1,final.2.2.2.2.2,eq,?_⟩,⟨time,space.space,space.exit⟩,?_⟩
  · rw [← answer_eq]
    exact back
  · rw [tr,put.1]
    rfl

end Examples.PackedCall
