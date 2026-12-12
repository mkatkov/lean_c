import LeanC.Native.Certificate

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def IntegerMatches (lookup : IntegerBindings) (le : temp_env) : Prop :=
  ∀ i k x, lookup i = some (k, x) → PTree.get (tempId i) le = some (intValue k x)

theorem integerLiteral_exact {ge : genv} {e : env} {le : temp_env} {m : mem}
    (k : IntKind) (x : Int) :
    ExactValue ge e le m (integerLiteral k x) (intValue k x) := by
  cases k <;> try exact literal_exact _ _
  all_goals
    intro v
    constructor
    · intro ev
      cases ev with
      | const_long => rfl
      | eval_Elvalue _ _ _ _ _ loc _ => cases loc
    · rintro rfl
      exact .const_long _ _

variable {Γ : Type u} [CContext Γ]

/-- Structural induction over the existing source derivation. Each mixed
operation has already inserted its explicit common-type casts in the term. -/
theorem integer_exact_with {lookup : IntegerBindings} {le : temp_env}
    {d : IntegerDecl} {a : IntegerTerm Γ d} {z : Int} (run : a.Evaluates lookup z)
    {slot : Nat → IntKind → expr} {ge : genv} {e : env} {m : mem}
    (typed : ∀ i k, typeof (slot i k) = intType k)
    (matching : ∀ i k x, lookup i = some (k,x) → ExactValue ge e le m (slot i k) (intValue k x)) :
    ExactValue ge e le m (lowerIntegerWith slot a.tree) (intValue d.kind z) := by
  induction run with
  | literal k x _ => exact integerLiteral_exact k x
  | character c => exact integerLiteral_exact .u8 c.toNat
  | temp ref init _ => exact matching _ _ _ init
  | cast dst source ih =>
    refine cast_exact _ ih ?_
    rw [lowerIntegerWith_type typed, IntegerTerm.tree_kind]
    exact int_cast _ dst source.range _
  | unary op wide arg ok ih =>
    refine unary_exact _ ih ?_
    rw [lowerIntegerWith_type typed, IntegerTerm.tree_kind]
    exact unary_int_correct _ op wide arg.range ok
  | ring op wide lhs rhs ok il ir =>
    refine binary_exact _ il ir ?_
    rw [lowerIntegerWith_type typed, lowerIntegerWith_type typed, IntegerTerm.tree_kind, IntegerTerm.tree_kind]
    exact ring_correct _ _ op wide lhs.range rhs.range ok
  | division op wide lhs rhs safe il ir =>
    refine binary_exact _ il ir ?_
    rw [lowerIntegerWith_type typed, lowerIntegerWith_type typed, IntegerTerm.tree_kind, IntegerTerm.tree_kind]
    exact division_correct _ _ op wide lhs.range rhs.range safe
  | bitwise op wide _ _ il ir =>
    refine binary_exact _ il ir ?_
    rw [lowerIntegerWith_type typed, lowerIntegerWith_type typed, IntegerTerm.tree_kind, IntegerTerm.tree_kind]
    exact bit_correct _ _ op wide _ _
  | compare op wide lhs rhs il ir =>
    refine binary_exact _ il ir ?_
    rw [lowerIntegerWith_type typed, lowerIntegerWith_type typed, IntegerTerm.tree_kind, IntegerTerm.tree_kind]
    exact comparison_correct _ _ op wide lhs.range rhs.range
  | shift op wide lhs _ ok il ir =>
    refine binary_exact _ il ir ?_
    rw [lowerIntegerWith_type typed, lowerIntegerWith_type typed, IntegerTerm.tree_kind, IntegerTerm.tree_kind]
    exact shift_correct _ _ op _ wide lhs.range ok

theorem integer_exact {lookup : IntegerBindings} {le : temp_env}
    {d : IntegerDecl} {a : IntegerTerm Γ d} {z : Int} (run : a.Evaluates lookup z)
    (matching : IntegerMatches lookup le) (ge : genv) (e : env) (m : mem) :
    ExactValue ge e le m (lowerInteger a.tree) (intValue d.kind z) :=
  integer_exact_with (slot := fun i k => .Etempvar (tempId i) (intType k)) run
    (fun _ _ => rfl) (fun i k x ok => temp_exact _ (matching i k x ok))

variable {Input : Type v}

/-- One source term gives both the client's original expression and its
Clight AST. It must work for every input in the declared domain. -/
structure IntegerCorrect (d : IntegerDecl) (source : CExpr Γ d.type)
    (bindings : Input → IntegerBindings) (value : Input → Int) (code : expr) : Prop where
  source_term : ∃ a : IntegerTerm Γ d, a.expr = source ∧ lowerInteger a.tree = code ∧
    ∀ i, a.Evaluates (bindings i) (value i)
  type_correct : typeof code = intType d.kind
  evaluate : ∀ i, InRange d.kind (value i) ∧
    observeInt d.kind (intValue d.kind (value i)) = some (value i) ∧
    ∀ {le : temp_env}, IntegerMatches (bindings i) le →
      ∀ ge e m, ExactValue ge e le m code (intValue d.kind (value i))

/-- An operand lemma for use under the enclosing operation's contract. -/
theorem integer_lowering {bindings : Input → IntegerBindings} {value : Input → Int} {d : IntegerDecl}
    (a : CheckedInteger Γ bindings d value) :
    IntegerCorrect d a.term.expr bindings value (lowerInteger a.term.tree) := by
  refine ⟨⟨a.term, rfl, rfl, a.evaluates⟩, ?_, ?_⟩
  · rw [lowerInteger_type, IntegerTerm.tree_kind]
  · intro i
    have run := a.evaluates i
    exact ⟨run.range, observe_int run.range, fun matching => integer_exact run matching⟩

end LeanC.Native
