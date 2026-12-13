import LeanC.Native.ScalarExpr

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.FloatModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Values (val)
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {Γ : Type u} [CContext Γ] {d : ScalarDecl} {lookup : IntegerBindings}

/-- Only the integer and floating leaves must be defined. This condition
places no assumption on any subsequent conversion, even nested casts. -/
def ScalarInputsReady (lookup : IntegerBindings) : {d : ScalarDecl} → ScalarTerm Γ [] d → Prop
  | _, .parameter j _ _ => Fin.elim0 j
  | _, .integer a => ∃ z, a.Evaluates lookup z
  | _, .floating a => ∃ v, a.Evaluates lookup v
  | _, .floatDivide l r | _, .floatRing _ l r | _, .floatCompare _ l r =>
      ScalarInputsReady lookup l ∧ ScalarInputsReady lookup r
  | _, .floatNeg a | _, .floatNot a | _, .intCast _ a | _, .floatCast _ a
  | _, .fromInteger _ a | _, .fromFloat _ a => ScalarInputsReady lookup a

theorem scalar_inputs_ready {a : ScalarTerm Γ [] d} {obs}
    (h : a.Evaluates .x86_64 lookup obs) : ScalarInputsReady lookup a := by
  induction h with
  | parameter j => exact Fin.elim0 j
  | integer h | floating h => exact ⟨_, h⟩
  | floatDivide _ _ il ir | floatRing _ _ _ il ir | floatCompare _ _ _ il ir => exact ⟨il, ir⟩
  | floatNeg _ ih | floatNot _ ih | intCast _ _ ih | floatCast _ _ ih
  | fromInteger _ _ ih | fromFloat _ _ _ ih => exact ih

private theorem same_result {x y : val} {obs} (hx : ScalarResult d obs x) (hy : ScalarResult d obs y) :
    x = y := by
  cases d <;> cases obs <;> simp only [ScalarResult] at hx hy
  · exact hx.2.1.trans hy.2.1.symm
  · obtain ⟨l, hl, left⟩ := hx
    obtain ⟨r, hr, right⟩ := hy
    rw [observe_float.mp left, observe_float.mp right, hl.unique hr]

variable {ge : genv} {e : env} {le : temp_env} {m : mem}

variable {slot : Nat → IntKind → expr}
    (typed : ∀ i k, typeof (slot i k) = intType k)
    (matching : ∀ i k x, lookup i = some (k,x) → ExactValue ge e le m (slot i k) (intValue k x))

include typed matching in
private theorem source_of_eval (a : ScalarTerm Γ [] d)
    (ready : ScalarInputsReady lookup a) {v : val}
    (run : eval_expr ge e le m (lowerScalarExprWith slot a) v) :
    ∃ z : d.Value, a.Evaluates .x86_64 lookup (d.observe z) := by
  induction a generalizing v with
  | parameter j => exact Fin.elim0 j
  | integer a =>
    obtain ⟨z, h⟩ := ready
    exact ⟨z, .integer h⟩
  | floating a =>
    obtain ⟨z, h⟩ := ready
    exact ⟨z, .floating h⟩
  | floatDivide _ _ il ir | floatRing _ _ _ il ir | floatCompare _ _ _ il ir =>
    rw [lowerScalarExprWith] at run
    cases run with
    | binary _ _ _ _ _ _ _ hl hr _ =>
      obtain ⟨x, hx⟩ := il ready.1 hl
      obtain ⟨y, hy⟩ := ir ready.2 hr
      first
      | exact ⟨_, .floatDivide hx hy⟩
      | exact ⟨_, .floatRing _ hx hy⟩
      | exact ⟨_, .floatCompare _ hx hy⟩
    | eval_Elvalue _ _ _ _ _ loc _ => cases loc
  | floatNeg _ ih | floatNot _ ih =>
    rw [lowerScalarExprWith] at run
    cases run with
    | unary _ _ _ _ _ ha _ =>
      obtain ⟨_, hx⟩ := ih ready ha
      first | exact ⟨_, .floatNeg hx⟩ | exact ⟨_, .floatNot hx⟩
    | eval_Elvalue _ _ _ _ _ loc _ => cases loc
  | intCast _ _ ih | floatCast _ _ ih | fromInteger _ _ ih =>
    rw [lowerScalarExprWith] at run
    cases run with
    | cast _ _ _ _ ha _ =>
      obtain ⟨_, hx⟩ := ih ready ha
      first | exact ⟨_, .intCast _ hx⟩ | exact ⟨_, .floatCast _ hx⟩ | exact ⟨_, .fromInteger _ hx⟩
    | eval_Elvalue _ _ _ _ _ loc _ => cases loc
  | @fromFloat k fmt arg ih =>
    rw [lowerScalarExprWith] at run
    cases run with
    | cast _ _ _ _ ha hop =>
      obtain ⟨u, hu⟩ := ih ready ha
      obtain ⟨_, ⟨_, repr, bits⟩, exactArg⟩ := scalar_expr_at hu typed matching
      rw [(exactArg _).mp ha, observe_float.mp bits, lowerScalarExprWith_type typed, scalarExprType,
        float_to_int k repr] at hop
      cases h : floatToInt fmt k u with
      | none => rw [h] at hop; contradiction
      | some z => exact ⟨z, .fromFloat k hu h⟩
    | eval_Elvalue _ _ _ _ _ loc _ => cases loc

include typed matching in
/-- Under the same leaf assumptions, conversion failure anywhere in a
strict scalar term precludes a result for either slot representation. -/
theorem scalar_domain_exact_with (a : ScalarTerm Γ [] d)
    (ready : ScalarInputsReady lookup a) (v : val) :
    eval_expr ge e le m (lowerScalarExprWith slot a) v ↔
      ∃ obs, a.Evaluates .x86_64 lookup obs ∧ ScalarResult d obs v := by
  constructor
  · intro run
    obtain ⟨z, hz⟩ := source_of_eval typed matching a ready run
    obtain ⟨_, repr, exactArg⟩ := scalar_expr_at hz typed matching
    rw [(exactArg _).mp run]
    exact ⟨_, hz, repr⟩
  · rintro ⟨obs, h, rep⟩
    obtain ⟨_, result, run⟩ := scalar_expr_at h typed matching
    exact (run v).mpr (same_result rep result)

theorem scalar_domain_exact (init : IntegerMatches lookup le) (a : ScalarTerm Γ [] d)
    (ready : ScalarInputsReady lookup a) (ge : genv) (e : env) (m : mem) (v : val) :
    eval_expr ge e le m (lowerScalarExpr a) v ↔
      ∃ obs, a.Evaluates .x86_64 lookup obs ∧ ScalarResult d obs v :=
  scalar_domain_exact_with (fun _ _ => rfl)
    (fun i k x found => temp_exact _ (init i k x found)) a ready v

end LeanC.Native
