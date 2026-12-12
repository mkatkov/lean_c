import LeanC.ControlConstruction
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

/-- A control leaf needs a proof only when execution reaches it. This
lemma consumes that run and makes no independent certificate for the leaf. -/
theorem i32_coverage {source : CExpr Γ CInt32Type} {bindings : I32Bindings Γ} {z}
    (run : I32EvaluatesIn bindings source z) :
    let code := lower (I32.reify source (I32.covers run))
    typeof code = scalarType .signedInt ∧
      ∀ {le : temp_env}, Matches bindings.lookup le →
        ∀ ge e m, Fits z ∧ Exact ge e le m code z := by
  refine ⟨?_,fun matching ge e m => lower_correct _ matching ge e m
    ((I32.reify_iff source _ bindings z).mpr run)⟩
  rw [lower_type]
  obtain ⟨t,rfl⟩ := I32.covers run
  rw [I32.reify_exact t (I32.covers run)]
  cases t <;> rfl

variable {scope : List Type} {Input : Type v}

/-- The context, inputs, intended result and exact code are part of the
claim. The client never has to establish a source run after lowering. -/
structure I32Correct (ctx : ScopedDraft scope) (source : CExpr (ScopedDraft scope) CInt32Type)
    (bindings : Input → I32Bindings (ScopedDraft scope)) (result : Input → Int) (code : expr) : Prop where
  defined : source.DefinedI32 ctx bindings result
  lowered : code = lower (I32.reify source defined.admitted)
  type_correct : typeof code = scalarType .signedInt
  evaluate : ∀ i, ∀ {le : temp_env}, Matches (bindings i).lookup le →
    ∀ ge e m, Fits (result i) ∧ Exact ge e le m code (result i)

def certifyI32 {ctx : ScopedDraft scope} (source : CExpr (ScopedDraft scope) CInt32Type)
    {bindings : Input → I32Bindings (ScopedDraft scope)} {result : Input → Int}
    (h : source.DefinedI32 ctx bindings result) :
    { code : expr // I32Correct ctx source bindings result code } := by
  refine ⟨lower (I32.reify source h.admitted),h,rfl,?_,fun i => (i32_coverage (h.value i)).2⟩
  obtain ⟨i⟩ := h.domain
  exact (i32_coverage (h.value i)).1

/-- Inputs outside the declared scope are irrelevant to the computation. -/
theorem Matches.inScope {b : Nat → Option Int} {le : temp_env} (h : Matches b le)
    (scope : List Type) : Matches (CheckedScalar.inScope scope b) le := by
  intro i x found
  unfold CheckedScalar.inScope at found
  split at found
  · exact h _ _ found
  · contradiction

/-- Fix one tree for all inputs. Both the source resource proof and
the evaluations concern the expression supplied by the checked operands. -/
structure ScalarCorrect (ctx : ScopedDraft scope) (source : CExpr (ScopedDraft scope) (ScalarType k))
    (bindings : Input → Nat → Option Int) (value : Input → Int) (code : expr) : Prop where
  resources : CExpr.ResourceProof ctx source
  domain : Nonempty Input
  source_term : ∃ tree, code = lower tree ∧ ∀ i, ScalarEval (bindings i) k source tree (value i)
  type_correct : typeof code = scalarType k
  evaluate : ∀ i, ∀ {le : temp_env}, Matches (CheckedScalar.inScope scope (bindings i)) le →
    ∀ ge e m, Fits (value i) ∧ Exact ge e le m code (value i)

def certifyScalar {bindings : Input → Nat → Option Int} {value : Input → Int}
    [Nonempty Input] {ctx : ScopedDraft scope}
    (a : CheckedScalar (ScopedDraft scope) bindings k value) (resources : CExpr.ResourceProof ctx a.expr) :
    { code : expr // ScalarCorrect (k := k) ctx a.expr bindings value code } := by
  refine ⟨lower a.tree,resources,inferInstance,⟨a.tree,rfl,a.evaluates⟩,?_,?_⟩
  · rw [lower_type, a.type_correct]
  · intro i le matching ge e m
    exact lower_correct _ matching ge e m (a.evaluates i).inScope.correct.2

end LeanC.Native
