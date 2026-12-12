import LeanC.Native.Certificate
import CompCert4Lean.Common.Smallstep

namespace LeanC.Native
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Cfrontend.Cop (bool_val)
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Lib
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Each intermediate state has exactly one transition, with empty trace.
The final state may continue to execute the enclosing program. -/
inductive Silent (xi : ExternalCalls) (ge : genv) : Nat → state → state → Prop where
  | done (s) : Silent xi ge 0 s s
  | next {s s' last n} (step : ∀ tr t, step1 xi ge s tr t ↔ tr = E0 ∧ t = s')
      (rest : Silent xi ge n s' last) : Silent xi ge (n+1) s last

variable {xi : ExternalCalls} {ge : genv} {e : env} {le : temp_env} {m : mem}

theorem Silent.exact {n s last} (run : Silent xi ge n s last) tr t :
    starN (step1 xi) ge n s tr t ↔ tr = E0 ∧ t = last := by
  induction run generalizing tr t with
  | done =>
    constructor
    · intro h; cases h; exact ⟨rfl, rfl⟩
    · rintro ⟨rfl, rfl⟩; exact .refl _
  | next step _ ih =>
    constructor
    · intro h
      cases h with
      | step _ _ _ _ _ _ _ first rest eq =>
        obtain ⟨rfl, rfl⟩ := (step _ _).mp first
        obtain ⟨rfl, rfl⟩ := (ih _ _).mp rest
        exact ⟨eq, rfl⟩
    · rintro ⟨rfl, rfl⟩
      exact .step _ _ _ _ _ _ _ ((step _ _).mpr ⟨rfl, rfl⟩) ((ih _ _).mpr ⟨rfl, rfl⟩) rfl

theorem truth {x : Int} (fits : Fits x) (m : mem) :
    bool_val (represent x) (scalarType .signedInt) m = some (decide (x ≠ 0)) := by
  change some (!(Integers.Int.eq (word x) (word 0))) = _
  by_cases zero : x = 0
  · subst x; rfl
  · rw [neq_word fits (by decide) zero, decide_eq_true zero]
    rfl

theorem Exact.step_if {a : expr} {x : Int} (value : Exact ge e le m a x)
    (ty : typeof a = scalarType .signedInt) (fits : Fits x)
    (xi : ExternalCalls) f yes no k tr next :
    step1 xi ge (.State f (.Sifthenelse a yes no) k e le m) tr next ↔
      tr = E0 ∧ next = .State f (if x ≠ 0 then yes else no) k e le m := by
  have test : bool_val (represent x) (typeof a) m = some (decide (x ≠ 0)) := by
    rw [ty, truth fits]
  have branch : (if decide (x ≠ 0) then yes else no) = (if x ≠ 0 then yes else no) := by simp
  constructor
  · intro run
    cases run with
    | step_ifthenelse _ _ _ _ _ _ _ _ _ _ ev flag =>
      rw [(value _).mp ev, test] at flag
      cases flag
      rw [branch]
      exact ⟨rfl, rfl⟩
    | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all
  · rintro ⟨rfl, rfl⟩
    rw [← branch]
    exact .step_ifthenelse _ _ _ _ _ _ _ _ _ _ ((value _).mpr rfl) test

end LeanC.Native
