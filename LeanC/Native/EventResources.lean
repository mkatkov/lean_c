import LeanC.Native.CertifiedExpression

namespace LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.Events (event E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- One observable transition preserving all permissions and contents.
Extensions can inspect the event, the pre-state and the successor. -/
def eventHistory (allowed : event → Prop) : Evidence := fun _ s xs last =>
  ∃ ev, allowed ev ∧ xs = [([ev],last)] ∧ memoryOf last = memoryOf s

variable {allowed : event → Prop} {size : Nat} {s last : state} {xs : History}

theorem eventHistory.single (h : eventHistory allowed size s xs last) :
    ∃ ev, allowed ev ∧ events xs = [ev] := by
  obtain ⟨ev,ok,rfl,_⟩ := h
  exact ⟨ev,ok,rfl⟩

theorem eventHistory.budget (h : eventHistory allowed size s xs last) :
    Budget s xs last 1 0 0 := by
  obtain ⟨ev,_,rfl,same⟩ := h
  refine ⟨Nat.le_refl _,?_,by rw [same]; exact Extra.same _⟩
  intro x hx
  rw [List.mem_singleton.mp hx]
  change Extra _ (memoryOf last) 0
  rw [same]
  exact Extra.same _

instance (allowed : event → Prop) (v : CellCost) : HistoryLaw (eventHistory allowed) temporaryBytes v where
  sound _ _ h := by
    have budget := h.budget
    obtain ⟨_,_,rfl,_⟩ := h
    exact budget.relax (Nat.le_refl _) (Nat.zero_le _) (Nat.le_refl _)

variable {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    {xi : ExternalCalls} {ge : genv} {fn : function} {c : cont} {e : env}
    {le : temp_env} {m : mem} {code : statement} {post : Post}

/-- Progress needs one possible input. Correctness and resources must
hold for every choice of the external environment. -/
theorem Executes.event [Supports (eventHistory allowed) extras ctx.store]
    (progress : ∃ tr next, step1 xi ge (.State fn code c e le m) tr next)
    (all : ∀ tr next, step1 xi ge (.State fn code c e le m) tr next →
      ∃ ev le', tr = [ev] ∧ allowed ev ∧ next = .State fn .Sskip c e le' m ∧ post [ev] le' m)
    (size : Nat) :
    Executes (required extras) (withExtras oneStepCosts ctx.store) size xi ge fn c e le m code post := by
  let start := state.State fn code c e le m
  have run : standard.Guarantees oneStepCosts size xi ge start
      (fun ys t => (∃ le', t = .State fn .Sskip c e le' m ∧ post (events ys) le' m) ∧
        eventHistory allowed size start ys t) := by
    refine .step progress ?_
    intro tr next h
    obtain ⟨ev,le',rfl,ok,rfl,done⟩ := all tr next h
    let stop := state.State fn .Sskip c e le' m
    have facts : eventHistory allowed size start [([ev],stop)] stop := ⟨ev,ok,rfl,rfl⟩
    exact .done ⟨⟨⟨le',rfl,done⟩,facts⟩, standard_iff.mpr facts.budget⟩
  apply Total.weaken (include_history (ctx := ctx) (extras := extras) (eventHistory allowed)
    run (fun _ _ h => h.2))
  rintro ys t ⟨⟨⟨le',eq,done⟩,_⟩,cost⟩
  exact ⟨⟨le',m,eq,done⟩,cost⟩

end LeanC.Native.Resource
