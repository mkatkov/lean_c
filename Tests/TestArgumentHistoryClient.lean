import Examples.NativeArrayAfter
import Tests.TestArgumentHistory

/-! Run two argument lists from their actual initial memories.
The first selection repeats one slot. The second uses two different
slots in reverse declaration order. Both carry a source cap on stores, returns and dispatches. -/
namespace TestArgumentHistoryClient
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Static
open LeanC.Native.Resource LeanC.Native.ArgumentHistory Examples.CopyIndex
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

theorem repeated :
    let ge := globalenv counted.linked
    ∃ m, Genv.init_mem (image counted.linked) = some m ∧
      ∀ xi f k le, let start := state.State f sumDelivered.val k empty_env le m
        Total xi ge start fun xs last =>
          Actual xi ge start xs last ∧
          Traced xi ge lit (tempId 0) xs last [[dst,middle],[dst,middle]] ∧
          (∃ out after, last = .State f .Sskip k empty_env out after ∧
            PTree.get (tempId pairSlots.length) out = some (.Vint (word 2))) ∧
          events xs = E0 ∧ Budget start xs last 28 3 0 := by
  intro ge
  obtain ⟨⟨m,init,live⟩,links⟩ := counted.initialized
  rw [show element lit.source = data 2 from funext changed.1] at live
  refine ⟨m,init,?_⟩
  intro xi f k le start
  apply Total.weaken (implements counted Fin.val .nil _ standard_tick (i := 2) xi f k le links live)
  rintro xs last ⟨path,logs,⟨_,_,_,done,result,_⟩,quiet,cost,_⟩
  exact ⟨path,logs,⟨_,_,done,result⟩,quiet,cost⟩

/-- The global destination list would also fit a partition after the
first store. At the same arity the actual return boundary excludes that
partition. A shorter report is possible if the arity is forgotten. -/
theorem distinct :
    let ge := globalenv Mixed.counted.linked
    ∃ m, Genv.init_mem (image Mixed.counted.linked) = some m ∧
      ∀ xi f k le, let start := state.State f Mixed.delivered.val k empty_env le m
        Total xi ge start fun xs last =>
          Actual xi ge start xs last ∧
          Traced xi ge lit (tempId 0) xs last [[dst,middle],[dst]] ∧
          Traced xi ge lit (tempId 0) xs last [[dst,middle]] ∧
          ¬ Traced xi ge lit (tempId 0) xs last [[dst],[middle,dst]] ∧
          (∀ js, WriteHistory.Nested xi ge lit (tempId 0) (suffix 1 xs) last js ↔ js = [dst]) ∧
          (∃ out after, last = .State f .Sskip k empty_env out after ∧
            PTree.get (tempId Mixed.slots.length) out = some (.Vint (word 2))) ∧
          events xs = E0 ∧ Budget start xs last 25 3 0 := by
  intro ge
  obtain ⟨⟨m,init,live⟩,links⟩ := Mixed.counted.initialized
  refine ⟨m,init,?_⟩
  intro xi f k le start
  apply Total.weaken (implements Mixed.counted Mixed.size .nil _ standard_tick
    (i := ⟨element lit.source,initial_valid lit⟩) xi f k le links live)
  rintro xs last ⟨path,logs,⟨_,_,_,done,result,_⟩,quiet,cost,_⟩
  change Traced xi ge lit (tempId 0) xs last [[dst,middle],[dst]] at logs
  refine ⟨path,logs,TestArgumentHistory.shorter logs 1,?_,logs.position ⟨1,by decide⟩,⟨_,_,done,result⟩,quiet,cost⟩
  intro shifted
  exact absurd (logs.unique shifted rfl) (by decide)

end TestArgumentHistoryClient
