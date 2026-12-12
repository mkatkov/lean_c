import LeanC.Construction
import LeanC.Native.CertifiedExpression

/-!
A single translation theorem for every source-defined I32 expression.
The interface receives a LeanC proof, before any target-specific data.
-/
namespace LeanC.CExpr.DefinedI32
open LeanC.Clight LeanC.Native LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {ctx : ScopedDraft scope} {I : Type u}
    {source : CExpr (ScopedDraft scope) CInt32Type}
    {bindings : I → I32Bindings (ScopedDraft scope)} {result : I → Int}
    (h : source.DefinedI32 ctx bindings result)

include h in
theorem admitted : I32.Admitted source := by
  obtain ⟨i⟩ := h.domain
  exact I32.covers (h.value i)

/-- One expression for the entire input family. -/
def lower : expr := (certifyI32 source h.admitted).val

theorem correct : I32Correct source h.lower :=
  (certifyI32 source h.admitted).property

/-- Every source binding environment has a Clight realization. A client
can also supply any other matching environment. -/
theorem initialized (env : I32Bindings (ScopedDraft scope)) :
    ∃ le : temp_env, Matches env.lookup le := by
  have prefixOK : ∀ k : Nat, ∃ le : temp_env, ∀ i < k, ∀ x, env.lookup i = some x →
      PTree.get (tempId i) le = some (represent x) := by
    intro k
    induction k with
    | zero => exact ⟨PTree.empty _, fun _ lt => False.elim (by omega)⟩
    | succ k ih =>
      obtain ⟨le,prior⟩ := ih
      cases found : env.lookup k with
      | none =>
        refine ⟨le,?_⟩
        intro i lt x hx
        by_cases last : i = k
        · subst i; rw [found] at hx; contradiction
        exact prior i (by omega) x hx
      | some z =>
        refine ⟨PTree.set (tempId k) (represent z) le,?_⟩
        intro i lt x hx
        by_cases last : i = k
        · subst i
          rw [found] at hx
          cases hx
          exact PTree.gss _ _ _
        exact (PTree.gso (represent z) le (fun eq => last (tempId_injective eq))).trans
          (prior i (by omega) x hx)
  obtain ⟨le,ok⟩ := prefixOK scope.length
  refine ⟨le,fun i x hx => ?_⟩
  obtain ⟨lt,_⟩ := List.getElem?_eq_some_iff.mp (env.valid i x hx).1
  exact ok i lt x hx

/-- No proof about a particular generated expression is required from its
author. Clight executes the assignment silently, preserving memory and
every temporary other than the selected destination. -/
theorem implements (i : I) {le : temp_env} (init : Matches (bindings i).lookup le)
    (ge : genv) (e : env) (m : CompCert4Lean.Common.Memory.mem)
    (xi : CompCert4Lean.Common.ExternalCalls.ExternalCalls)
    (fn : function) (dst : ident) (k : cont) (size : Nat) :
    let start := state.State fn (.Sset dst h.lower) k e le m
    let finish := state.State fn .Sskip k e (PTree.set dst (represent (result i)) le) m
    typeof h.lower = scalarType .signedInt ∧ Fits (result i) ∧
    Exact ge e le m h.lower (result i) ∧
    Resource.standard.Guarantees pureCosts size xi ge start (Resource.Pure start 1 finish) := by
  obtain ⟨ok,eval⟩ := h.correct.evaluate (h.value i) init ge e m
  exact ⟨h.correct.type_correct,ok,eval,value_resources eval size xi fn dst k⟩

/-- Attach the existing context's history laws to the same assignment. -/
def assign (dst : ident) (size : I → Nat)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    Certified ctx extras source
      (fun src stmt => ∃ a, stmt = .Sset dst a ∧ I32Correct src a) size
      (fun i _ _ _ le _ => Matches (bindings i).lookup le)
      (fun i le m tr last after => tr = E0 ∧ after = m ∧
        last = PTree.set dst (represent (result i)) le) := by
  refine ⟨h.resources,.Sset dst h.lower,pureCosts,⟨_,rfl,h.correct⟩,?_⟩
  intro i xi ge fn k e le m init
  have run := (h.implements i init ge e m xi fn dst k (size i)).2.2.2
  apply Total.weaken (include_context (extras := extras) (ctx := ctx) run)
  exact fun _ _ step => ⟨⟨_,_,step.1.result,step.1.silent,rfl,rfl⟩,step.2⟩

end LeanC.CExpr.DefinedI32
