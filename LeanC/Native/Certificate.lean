import LeanC.Native.Scalar

namespace LeanC.Native
open LeanC.Clight
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.Values (val)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Consuming a pure expression costs one Clight transition. The result goes
to the requested temporary and the same memory is passed to the continuation. -/
theorem ExactValue.step_set {ge : genv} {e : env} {le : temp_env} {m : mem} {a : expr} {x : val}
    (value : ExactValue ge e le m a x) (xi : ExternalCalls) f dst k tr next :
    step1 xi ge (.State f (.Sset dst a) k e le m) tr next ↔
      tr = E0 ∧ next = .State f .Sskip k e (PTree.set dst x le) m := by
  constructor
  · intro run
    cases run with
    | step_set _ _ _ _ _ _ _ _ evaluated =>
      rw [(value _).mp evaluated]
      exact ⟨rfl, rfl⟩
    | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all
  · rintro ⟨rfl, rfl⟩
    exact .step_set _ _ _ _ _ _ _ _ ((value _).mpr rfl)

variable {Γ : Type u} [CContext Γ]

/-- Lowering accepts an original expression, with evidence of built-in operator
membership. The source judgment supplies the definedness contract for each run. -/
structure I32Correct (source : CExpr Γ CInt32Type) (code : expr) : Prop where
  type_correct : typeof code = scalarType .signedInt
  evaluate : ∀ {bindings : I32Bindings Γ} {z}, I32EvaluatesIn bindings source z →
    ∀ {le : temp_env}, Matches bindings.lookup le →
    ∀ ge e m, Fits z ∧ Exact ge e le m code z

def certifyI32 (source : CExpr Γ CInt32Type) (member : I32.Admitted source) :
    { code : expr // I32Correct source code } := by
  refine ⟨lower (I32.reify source member), ?_, ?_⟩
  · rw [lower_type]
    obtain ⟨t, rfl⟩ := member
    rw [I32.reify_exact t ⟨t, rfl⟩]
    cases t <;> rfl
  · intro bindings z derivation le matching ge e m
    exact lower_correct _ matching ge e m ((I32.reify_iff source member bindings z).mpr derivation)

/-- Every derivable expression is covered, including directly constructed syntax. -/
theorem i32_coverage {source : CExpr Γ CInt32Type} {bindings : I32Bindings Γ} {z}
    (run : I32EvaluatesIn bindings source z) :
    ∃ member : I32.Admitted source, I32Correct source (certifyI32 source member).val :=
  ⟨I32.covers run, (certifyI32 source (I32.covers run)).property⟩

variable {Input : Type v}

/-- A public certificate includes the original source derivation and the target
result on the entire input family. The expression can be projected before the
input environment or a machine memory is chosen. -/
structure ScalarCorrect (source : CExpr Γ (ScalarType k)) (bindings : Input → Nat → Option Int)
    (value : Input → Int) (code : expr) : Prop where
  type_correct : typeof code = scalarType k
  evaluate : ∀ i, (∃ tree, ScalarEval (bindings i) k source tree (value i) ∧ code = lower tree) ∧
    ∀ {le : temp_env}, Matches (bindings i) le →
      ∀ ge e m, Fits (value i) ∧ Exact ge e le m code (value i)

def certifyScalar {bindings : Input → Nat → Option Int} {value : Input → Int}
    (a : CheckedScalar Γ bindings k value) :
    { code : expr // ScalarCorrect (k := k) a.expr bindings value code } := by
  refine ⟨lower a.tree, ?_, ?_⟩
  · rw [lower_type, a.type_correct]
  · intro i
    have source := a.evaluates i
    have result := source.correct.2
    exact ⟨⟨a.tree, source, rfl⟩, fun matching ge e m => lower_correct _ matching ge e m result⟩

end LeanC.Native
