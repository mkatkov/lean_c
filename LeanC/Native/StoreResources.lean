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

private theorem store_step {chunk b off v}
    (stored : Mem.store chunk m b off v = some after)
    (step : ∀ tr next, step1 xi ge (.State fn code c e le m) tr next ↔
      tr = E0 ∧ next = .State fn .Sskip c e le after)
    (size : Nat) :
    let start := state.State fn code c e le m
    let stop := state.State fn .Sskip c e le after
    standard.Guarantees oneStepCosts size xi ge start
      (fun xs t => t = stop ∧ storeHistory size start xs t) := by
  intro start stop
  refine .step ⟨_, _, (step _ _).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr next actual
  obtain ⟨rfl,rfl⟩ := (step _ _).mp actual
  have h : storeHistory size start [(E0,stop)] stop := ⟨rfl, _, _, _, _, stored⟩
  exact .done ⟨⟨rfl, h⟩, standard_iff.mpr (store_budget h)⟩

theorem Executes.store [Supports storeHistory extras ctx.store] {chunk b off v}
    (stored : Mem.store chunk m b off v = some after)
    (step : ∀ tr next, step1 xi ge (.State fn code c e le m) tr next ↔
      tr = E0 ∧ next = .State fn .Sskip c e le after)
    (finish : post E0 le after) (size : Nat) :
    Executes (required extras) (withExtras oneStepCosts ctx.store) size xi ge fn c e le m code post := by
  have run := store_step stored step size
  apply Total.weaken (include_history (ctx := ctx) (extras := extras) storeHistory run
    (fun _ _ h => h.2))
  rintro xs last ⟨⟨rfl, rfl, _⟩, costs⟩
  exact ⟨⟨le, after, rfl, finish⟩, costs⟩


/-- Conditional tests followed by one actual store. Users can count tests
and inspect both the control path and the stored bytes. -/
def guardedStoreHistory (limit : Nat) : Evidence := fun size s xs t =>
  ∃ n mid ys, n ≤ limit ∧ Pure s n mid ys mid ∧
    storeHistory size mid [(E0,t)] t ∧ xs = ys ++ [(E0,t)]

theorem guardedStoreHistory.silent {limit size s xs t}
    (facts : guardedStoreHistory limit size s xs t) : events xs = E0 := by
  obtain ⟨_,_,_,_,tests,_,rfl⟩ := facts
  rw [events_append, tests.silent]
  rfl

def testedCosts (limit : Nat) := costs ⟨fun _ => limit + 1⟩ CResource.zero CResource.zero

theorem guardedStoreHistory.budget {limit size s xs t}
    (facts : guardedStoreHistory limit size s xs t) : Budget s xs t (limit+1) 0 0 := by
  obtain ⟨_,_,_,bound,tests,store,rfl⟩ := facts
  exact (tests.budget.seq (store_budget store)).relax (Nat.succ_le_succ bound)
    (Nat.le_refl _) (Nat.le_refl _)

instance (limit : Nat) (v : CellCost) : HistoryLaw (guardedStoreHistory limit) temporaryBytes v where
  sound size _ h := by
    obtain ⟨n, _, ys, _, tests, store, rfl⟩ := h
    have bound := tests.budget.seq (store_budget store)
    change Budget _ _ _ (List.length (ys ++ [_])) (v.val size) 0
    rw [List.length_append, tests.length]
    exact bound.relax (Nat.le_refl _) (Nat.zero_le _) (Nat.le_refl _)

/-- A branch-dependent address may choose which assignment is reached.
The time budget covers the tests and the selected store exactly once. -/
theorem Executes.guardedStore {limit n : Nat} [Supports (guardedStoreHistory limit) extras ctx.store]
    {chunk b off v} {selected : statement}
    (tests : Silent xi ge n (.State fn code c e le m) (.State fn selected c e le m))
    (bound : n ≤ limit) (stored : Mem.store chunk m b off v = some after)
    (step : ∀ tr next, step1 xi ge (.State fn selected c e le m) tr next ↔
      tr = E0 ∧ next = .State fn .Sskip c e le after)
    (finish : post E0 le after) (size : Nat) :
    Executes (required extras) (withExtras (testedCosts limit) ctx.store) size xi ge fn c e le m code post := by
  let start := state.State fn code c e le m
  let stop := state.State fn .Sskip c e le after
  have run : standard.Guarantees (testedCosts limit) size xi ge start
      (fun xs t => t = stop ∧ guardedStoreHistory limit size start xs t) := by
    apply (pure_steps tests).thenDo
    intro ys mid prev
    obtain rfl := prev.result
    apply Total.weaken (store_step stored step size)
    rintro xs last ⟨⟨rfl, store⟩, _⟩
    obtain rfl := store.1
    have facts : guardedStoreHistory limit size start (ys ++ [(E0,stop)]) stop :=
      ⟨_, _, _, bound, prev, store, rfl⟩
    exact ⟨⟨rfl,facts⟩, standard_iff.mpr facts.budget⟩
  apply Total.weaken (include_history (ctx := ctx) (extras := extras)
    (guardedStoreHistory limit) run (fun _ _ h => h.2))
  rintro xs last ⟨⟨rfl, facts⟩, costs⟩
  exact ⟨⟨le, after, rfl, facts.silent.symm ▸ finish⟩, costs⟩

end LeanC.Native.Resource
