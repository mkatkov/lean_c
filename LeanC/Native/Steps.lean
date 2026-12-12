import LeanC.Native.Certificate
import LeanC.Native.IntegerComparison
import CompCert4Lean.Common.Smallstep

namespace LeanC.Native
open LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Cfrontend.Cop (bool_val)
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Lib
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def memoryOf : state → mem
  | .State _ _ _ _ _ m | .Callstate _ _ _ m | .Returnstate _ _ m => m

/-- Each intermediate state has exactly one transition, with empty trace
and unchanged CompCert memory, including all permissions.
The final state may continue to execute the enclosing program. -/
inductive Silent (xi : ExternalCalls) (ge : genv) : Nat → state → state → Prop where
  | done (s) : Silent xi ge 0 s s
  | next {s s' last n} (step : ∀ tr t, step1 xi ge s tr t ↔ tr = E0 ∧ t = s')
      (preserves : memoryOf s' = memoryOf s)
      (rest : Silent xi ge n s' last) : Silent xi ge (n+1) s last

variable {xi : ExternalCalls} {ge : genv} {e : env} {le : temp_env} {m : mem}

theorem Silent.exact {n s last} (run : Silent xi ge n s last) tr t :
    starN (step1 xi) ge n s tr t ↔ tr = E0 ∧ t = last := by
  induction run generalizing tr t with
  | done =>
    constructor
    · intro h; cases h; exact ⟨rfl, rfl⟩
    · rintro ⟨rfl, rfl⟩; exact .refl _
  | next step _ _ ih =>
    constructor
    · intro h
      cases h with
      | step _ _ _ _ _ _ _ first rest eq =>
        obtain ⟨rfl, rfl⟩ := (step _ _).mp first
        obtain ⟨rfl, rfl⟩ := (ih _ _).mp rest
        exact ⟨eq, rfl⟩
    · rintro ⟨rfl, rfl⟩
      exact .step _ _ _ _ _ _ _ ((step _ _).mpr ⟨rfl, rfl⟩) ((ih _ _).mpr ⟨rfl, rfl⟩) rfl

theorem integer_truth {kind : IntKind} {x : Int} (fits : InRange kind x) (m : mem) :
    bool_val (intValue kind x) (intType kind) m = some (decide (x ≠ 0)) := by
  have h : bool_val (intValue kind x) (intType kind) m = some (!(eqAt kind x 0)) := by
    cases kind <;> rfl
  rw [h, eq_correct fits (by cases kind <;> decide)]
  by_cases zero : x = 0
  · subst x; rfl
  · rw [decide_eq_false zero, decide_eq_true zero]; rfl

theorem truth {x : Int} (fits : Fits x) (m : mem) :
    bool_val (represent x) (scalarType .signedInt) m = some (decide (x ≠ 0)) := by
  apply integer_truth (kind := .s32)
  change -2147483648 ≤ x ∧ x < 2147483648
  unfold Fits at fits
  omega

theorem ExactValue.step_if {a : expr} {kind : IntKind} {x : Int}
    (value : ExactValue ge e le m a (intValue kind x))
    (ty : typeof a = intType kind) (fits : InRange kind x)
    (xi : ExternalCalls) f yes no k tr next :
    step1 xi ge (.State f (.Sifthenelse a yes no) k e le m) tr next ↔
      tr = E0 ∧ next = .State f (if x ≠ 0 then yes else no) k e le m := by
  have test : bool_val (intValue kind x) (typeof a) m = some (decide (x ≠ 0)) := by
    rw [ty, integer_truth fits]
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
