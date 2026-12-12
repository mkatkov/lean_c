import LeanC.Native.CertifiedExpression

namespace LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- A store can change contents but never grants a new permission. -/
theorem Extra.store {m after : mem} {chunk b off v}
    (stored : Mem.store chunk m b off v = some after) : Extra m after 0 := by
  intro bytes unique all
  apply Extra.same m bytes unique
  intro a ha
  obtain ⟨access, absent⟩ := all a ha
  exact ⟨Mem.perm_store_2 _ _ _ _ _ _ stored a.1 a.2 _ _ access, absent⟩

/-- A resource law may inspect the actual stored chunk, value, address,
statement and successor. This step has no observable events. -/
def storeHistory : Evidence := fun _ s xs t =>
  xs = [(E0,t)] ∧ ∃ chunk b off v, Mem.store chunk (memoryOf s) b off v = some (memoryOf t)

private theorem store_budget {s xs t size} (h : storeHistory size s xs t) :
    Budget s xs t 1 0 0 := by
  obtain ⟨rfl, _, _, _, _, store⟩ := h
  refine ⟨Nat.le_refl _, ?_, Extra.store store⟩
  intro x hx
  rw [List.mem_singleton.mp hx]
  exact Extra.store store

instance (v : CellCost) : HistoryLaw storeHistory temporaryBytes v where
  sound _ _ h := by
    have bound := store_budget h
    obtain ⟨rfl, _⟩ := h
    exact bound.relax (Nat.le_refl _) (Nat.zero_le _) (Nat.le_refl _)

variable {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    {xi : ExternalCalls} {ge : genv} {fn : function} {c : cont} {e : env} {le : temp_env}
    {m after : mem} {code : statement} {post : Post}

theorem Executes.store [Supports storeHistory extras ctx.store] {chunk b off v}
    (stored : Mem.store chunk m b off v = some after)
    (step : ∀ tr next, step1 xi ge (.State fn code c e le m) tr next ↔
      tr = E0 ∧ next = .State fn .Sskip c e le after)
    (finish : post E0 le after) (size : Nat) :
    Executes (required extras) (withExtras oneStepCosts ctx.store) size xi ge fn c e le m code post := by
  let start := state.State fn code c e le m
  let stop := state.State fn .Sskip c e le after
  have run : standard.Guarantees oneStepCosts size xi ge start
      (fun xs t => t = stop ∧ storeHistory size start xs t) := by
    refine .step ⟨_, _, (step _ _).mpr ⟨rfl,rfl⟩⟩ ?_
    intro tr next actual
    obtain ⟨rfl,rfl⟩ := (step _ _).mp actual
    have h : storeHistory size start [(E0,stop)] stop := ⟨rfl, _, _, _, _, stored⟩
    exact .done ⟨⟨rfl, h⟩, standard_iff.mpr (store_budget h)⟩
  apply Total.weaken (include_history (ctx := ctx) (extras := extras) storeHistory run
    (fun _ _ h => h.2))
  rintro xs last ⟨⟨rfl, rfl, _⟩, costs⟩
  exact ⟨⟨le, after, rfl, finish⟩, costs⟩

end LeanC.Native.Resource
