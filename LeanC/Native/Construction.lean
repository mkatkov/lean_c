import LeanC.Native.ControlConstruction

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

/-- One expression for the entire input family. -/
def lower : expr := (certifyI32 source h).val

theorem correct : I32Correct ctx source bindings result h.lower :=
  (certifyI32 source h).property

/-- Every source binding environment has a Clight realization. A client
can also supply any other matching environment. -/
theorem initialized (env : I32Bindings (ScopedDraft scope)) :
    ∃ le : temp_env, Matches env.lookup le := by
  refine ⟨(Control.signedBindings env).temps scope.length,fun i x hx => ?_⟩
  obtain ⟨lt,_⟩ := List.getElem?_eq_some_iff.mp (env.valid i x hx).1
  exact IntegerBindings.temps_slot (Control.signedBindings env) _ _ lt (kind := .s32) (x := x)
    (by simp [Control.signedBindings,hx])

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
  obtain ⟨ok,eval⟩ := h.correct.evaluate i init ge e m
  exact ⟨h.correct.type_correct,ok,eval,value_resources eval size xi fn dst k⟩

/-- The existing control compiler reserves the first slot beyond the
scope and proves that every input remains available after assignment. -/
def assign (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :=
  h.control.assign size extras

theorem assign_exact (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    (h.assign size extras).code = .Sset (tempId scope.length) h.lower := rfl

end LeanC.CExpr.DefinedI32

namespace LeanC.Native
open LeanC.Clight LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}

/-- Exact admission criterion, stated entirely in source terms on the right.
In particular, a budget proof alone can never justify undefined arithmetic. -/
theorem i32_certifiable_iff (ctx : ScopedDraft scope) (a : CExpr (ScopedDraft scope) CInt32Type)
    (env : I → I32Bindings (ScopedDraft scope)) (result : I → Int) :
    (∃ code, I32Correct ctx a env result code) ↔
      Nonempty I ∧ ctx.admits a ∧ ∀ i, I32EvaluatesIn (env i) a (result i) := by
  constructor
  · rintro ⟨_,h⟩
    exact ⟨h.defined.domain,h.defined.resources.admission,h.defined.value⟩
  · rintro ⟨domain,allowed,run⟩
    let cert := certifyI32 (ctx := ctx) a (bindings := env) (result := result)
      ⟨.ofAdmission allowed,domain,run⟩
    exact ⟨cert.val,cert.property⟩

/-- Restricting the input domain or strengthening a budget cannot change
the output expression. Each context must still pass independently. -/
theorem I32Correct.same_code {J : Type v} {other : ScopedDraft scope}
    {a : CExpr (ScopedDraft scope) CInt32Type} {env : I → I32Bindings (ScopedDraft scope)}
    {env' : J → I32Bindings (ScopedDraft scope)} {result : I → Int} {result' : J → Int}
    {x y : expr} (h : I32Correct ctx a env result x) (h' : I32Correct other a env' result' y) :
    x = y := h.lowered.trans h'.lowered.symm

/-- The finite prefix suffices even if the mathematical lookup has infinite
support. The assignment is silent and preserves memory and all input slots. -/
theorem ScalarCorrect.implements {k : Model.Kind} {source : CExpr (ScopedDraft scope) (ScalarType k)}
    {bindings : I → Nat → Option Int} {result : I → Int} {code : expr}
    (h : ScalarCorrect (k := k) ctx source bindings result code) (i : I) :
    let lookup := CheckedScalar.inScope scope (bindings i)
    (∃ le, Matches lookup le) ∧
    ∀ {le : temp_env}, Matches lookup le →
      ∀ (ge : genv) (e : env) (m : CompCert4Lean.Common.Memory.mem)
        (xi : CompCert4Lean.Common.ExternalCalls.ExternalCalls) (fn : function) (k : cont) (size : Nat),
        let dst := tempId scope.length
        let last := PTree.set dst (represent (result i)) le
        let start := state.State fn (.Sset dst code) k e le m
        Matches lookup last ∧
        standard.Guarantees pureCosts size xi ge start
          (Resource.Pure start 1 (.State fn .Sskip k e last m)) := by
  let env : IntegerBindings := fun j => (bindings i j).map (.s32, ·)
  refine ⟨⟨env.temps scope.length,?_⟩,?_⟩
  · intro j x found
    unfold CheckedScalar.inScope at found
    split at found
    · exact env.temps_slot _ _ (by assumption) (kind := .s32) (x := x) (by simp [env,found])
    · contradiction
  · intro le init ge e m xi fn k size
    refine ⟨?_,value_resources (h.evaluate i init ge e m).2 size xi fn _ k⟩
    intro j x found
    have earlier : j < scope.length := by
      unfold CheckedScalar.inScope at found
      split at found
      · assumption
      · contradiction
    exact (PTree.gso _ _ (fun eq => Nat.ne_of_lt earlier (tempId_injective eq))).trans (init j x found)

end LeanC.Native
