import LeanC.ScalarConstruction
import LeanC.Native.CertifiedLimits

/-!
Every prepared scalar term has a lowering in its original scope. The input
and scratch temporaries are constructed independently of expression values.
-/
namespace LeanC.Clight
open LeanC.Native LeanC.Native.Resource IntegerModel FloatModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace IntegerBindings

def temps (b : IntegerBindings) : Nat → temp_env
  | 0 => PTree.empty _
  | k+1 =>
    match b k with
    | none => temps b k
    | some (kind,x) => PTree.set (tempId k) (intValue kind x) (temps b k)

theorem temps_slot (b : IntegerBindings) (k i : Nat) (inside : i < k)
    {kind : IntKind} {x : Int} (found : b i = some (kind,x)) :
    PTree.get (tempId i) (b.temps k) = some (intValue kind x) := by
  induction k with
  | zero => omega
  | succ k ih =>
    rw [temps]
    by_cases last : i = k
    · subst i
      rw [found]
      exact PTree.gss _ _ _
    have prior := ih (by omega)
    cases b k with
    | none => exact prior
    | some p =>
      exact (PTree.gso (intValue p.1 p.2) (b.temps k)
        (fun eq => last (tempId_injective eq))).trans prior

theorem inScope_slot {b : IntegerBindings} {scope : List Type} {i : Nat}
    {kind : IntKind} {x : Int} (found : b.inScope scope i = some (kind,x)) :
    i < scope.length ∧ b i = some (kind,x) := by
  unfold inScope at found
  split at found
  · exact ⟨by assumption,found⟩
  · contradiction

theorem initialized (b : IntegerBindings) (scope : List Type) :
    IntegerMatches (b.inScope scope) (b.temps scope.length) := by
  intro i kind x h
  exact b.temps_slot _ _ (inScope_slot h).1 (inScope_slot h).2

theorem fresh (b : IntegerBindings) (scope : List Type) :
    Control.FreshFor (tempId scope.length) (b.inScope scope) := by
  intro i kind x h eq
  exact Nat.ne_of_lt (inScope_slot h).1 (tempId_injective eq)

theorem restrict {b : IntegerBindings} {le : temp_env} (matched : IntegerMatches b le)
    (scope : List Type) : IntegerMatches (b.inScope scope) le :=
  fun i kind x h => matched i kind x (inScope_slot h).2

end IntegerBindings

namespace CheckedScalarExpr.Prepared
variable {I : Type u} {scope : List Type} {ctx : ScopedDraft scope}
    {bindings : I → IntegerBindings} {d : ScalarDecl} {result : I → d.Value}
    {a : CheckedScalarExpr (ScopedDraft scope) bindings d result .x86_64}

/-- One expression, fixed for the whole input domain. -/
def lower (_ : Prepared ctx a) : expr := lowerScalarExpr a.term

variable (h : Prepared ctx a)

theorem correct : ScalarExprCorrect d a.term.expr bindings result h.lower :=
  (certifyScalarExpr a).property

/-- Every input has a matching environment, with no constraints on lookup
outside the scope. The assignment preserves all the input slots. -/
theorem implements (i : I) :
    typeof h.lower = scalarExprType d ∧
    IntegerMatches ((bindings i).inScope scope) ((bindings i).temps scope.length) ∧
    ∃ v, ScalarResult d (d.observe (result i)) v ∧
      ∀ {le : temp_env}, IntegerMatches ((bindings i).inScope scope) le →
      ∀ (ge : genv) (e : env) (m : mem) (xi : ExternalCalls) (fn : function) (k : cont) (size : Nat),
        let dst := tempId scope.length
        let start := state.State fn (.Sset dst h.lower) k e le m
        let finish := state.State fn .Sskip k e (PTree.set dst v le) m
        ExactValue ge e le m h.lower v ∧
        IntegerMatches ((bindings i).inScope scope) (PTree.set dst v le) ∧
        standard.Guarantees pureCosts size xi ge start (Resource.Pure start 1 finish) := by
  obtain ⟨v,obs,run⟩ := ((certifyScalarExpr a.inScope).property.evaluate i).result
  refine ⟨h.correct.type_correct,IntegerBindings.initialized _ _,v,obs,?_⟩
  intro le matched ge e m xi fn k size
  have eval := run matched ge e m
  refine ⟨eval,?_,value_resources eval size xi fn _ k⟩
  intro j kind x found
  exact (PTree.gso v le ((bindings i).fresh scope j kind x found)).trans (matched j kind x found)

/-- The same construction composes with client-defined target resources. -/
def assign (h : Prepared ctx a) (size : I → Nat)
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :=
  certifyScalarIn ctx extras size a.inScope h.resources (tempId scope.length)
    (fun i => (bindings i).fresh scope)

theorem assign_exact (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :
    (h.assign size extras).code = .Sset (tempId scope.length) h.lower := rfl

end CheckedScalarExpr.Prepared
end LeanC.Clight
