import LeanC.Native.Main

/-! When does a finite budget imply termination? Here one unit is one
Clight transition. The postcondition can inspect the entire history. -/
namespace TestTimeBound
open LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {xi : ExternalCalls} {ge : genv} {s : state}

private theorem continuation {xs : History} {t : state} {P : History → state → Prop}
    (run : Total xi ge s P) (final : ∀ ys u, P ys u → ∃ r, final_state u r)
    (path : Actual xi ge s xs t) :
    Total xi ge t (fun ys u => P (xs ++ ys) u) := by
  induction xs generalizing s P with
  | nil => cases (show s = t from path); exact run
  | cons edge xs ih =>
    obtain ⟨tr,mid⟩ := edge
    cases run with
    | done finish =>
      obtain ⟨_,stop⟩ := final _ _ finish
      exact (stopped stop ⟨tr,mid,path.1⟩).elim
    | step _ next => exact ih (next _ _ path.1) (fun _ _ => final _ _) path.2

/-- For a fixed input, a finite bound on all prefixes supplies the
induction measure. Every nonfinal path must admit a next transition. -/
theorem bounded_iff (cap : Nat) (Q : History → state → Prop) :
    (Total xi ge s fun xs t => xs.length ≤ cap ∧ (∃ r, final_state t r) ∧ Q xs t) ↔
    ∀ xs t, Actual xi ge s xs t →
      xs.length ≤ cap ∧ (((∃ r, final_state t r) ∧ Q xs t) ∨ ∃ tr u, step1 xi ge t tr u) := by
  constructor
  · intro run xs t path
    have more := continuation run (fun _ _ h => h.2.1) path
    obtain ⟨ys,_,_,bound,_⟩ := more.execution
    rw [List.length_append] at bound
    refine ⟨by omega,?_⟩
    cases more with
    | done h => exact .inl (by simpa using h.2)
    | step can _ => exact .inr can
  · induction cap generalizing s Q with
    | zero =>
      intro all
      rcases all [] s rfl with ⟨ok,finish | ⟨tr,t,edge⟩⟩
      · exact .done ⟨ok,finish⟩
      · exact (Nat.not_succ_le_zero 0 (all [(tr,t)] t ⟨edge,rfl⟩).1).elim
    | succ n ih =>
      intro all
      rcases all [] s rfl with ⟨ok,finish | can⟩
      · exact .done ⟨ok,finish⟩
      refine .step can (fun tr t edge => ?_)
      have rest := ih (s := t) (fun ys u => Q ((tr,t)::ys) u) (by
        intro ys u path
        have h := all ((tr,t)::ys) u ⟨edge,path⟩
        exact ⟨Nat.le_of_succ_le_succ h.1,h.2⟩)
      exact rest.weaken (fun _ _ h => ⟨Nat.succ_le_succ h.1,h.2⟩)

/-- A work model can omit administrative transitions. It must still
bound their number for a fixed work allowance. The bridge here is an
explicit hypothesis for a given implementation and input. -/
theorem work_implies_total (work : History → Nat) (T : Nat → Nat) (n : Nat)
    (stepsFor : Nat → Nat) (Q : History → state → Prop)
    (bounded : ∀ xs t, Actual xi ge s xs t → work xs ≤ T n)
    (bridge : ∀ xs t, Actual xi ge s xs t → work xs ≤ T n → xs.length ≤ stepsFor (T n))
    (safe : ∀ xs t, Actual xi ge s xs t →
      ((∃ r, final_state t r) ∧ Q xs t) ∨ ∃ tr u, step1 xi ge t tr u) :
    Total xi ge s fun xs t => xs.length ≤ stepsFor (T n) ∧
      (∃ r, final_state t r) ∧ work xs ≤ T n ∧ Q xs t := by
  apply (bounded_iff _ _).mpr
  intro xs t path
  have paid := bounded xs t path
  exact ⟨bridge xs t path paid, (safe xs t path).imp_left fun h => ⟨h.1,paid,h.2⟩⟩

/-- A stuck state meets a zero prefix bound. It has no legal integer exit.
This is a state-level example, with no claim that an admitted program reaches it. -/
theorem stuck (xi : ExternalCalls) (ge : genv) (m : CompCert4Lean.Common.Memory.mem) :
    let t := state.Returnstate .Vundef .Kstop m
    (∀ xs last, Actual xi ge t xs last → xs.length ≤ 0) ∧
    ¬ Total xi ge t (fun _ last => ∃ r, final_state last r) := by
  intro t
  have blocked : ¬ ∃ tr u, step1 xi ge t tr u := by
    rintro ⟨_,_,edge⟩
    unfold t at edge
    cases edge
  constructor
  · intro xs last path
    cases xs with
    | nil => exact Nat.le_refl _
    | cons edge xs =>
      obtain ⟨tr,u⟩ := edge
      exact (blocked ⟨tr,u,path.1⟩).elim
  · intro run
    cases run with
    | done ok => obtain ⟨_,exit⟩ := ok; unfold t at exit; cases exit
    | step can _ => exact blocked can

end TestTimeBound
