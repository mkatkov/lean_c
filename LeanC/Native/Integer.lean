import LeanC.Native.Certificate
import LeanC.Native.IntegerBits
import LeanC.Native.IntegerDivision
import LeanC.Native.IntegerShift

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- As in the source declaration, a character byte is represented by U8. -/
def integerLiteral (k : IntKind) (x : Int) : expr :=
  match k with
  | .s64 | .u64 => .Econst_long (longWord x) (intType k)
  | _ => .Econst_int (word x) (intType k)

/-- A slot can be a temporary in the caller or a parameter stored in a
Clight frame. All operators use the same lowering in both environments. -/
def lowerIntegerWith (slot : Nat → IntKind → expr) : IntTree → expr
  | .intLit k x => integerLiteral k x
  | .intSlot k i => slot i k
  | .intCast k a => .Ecast (lowerIntegerWith slot a) (intType k)
  | .intRing op l r => .Ebinop (ringOperator op) (lowerIntegerWith slot l) (lowerIntegerWith slot r)
      (intType (commonInt (integerKind l) (integerKind r)))
  | .intDiv op l r => .Ebinop (divOperator op) (lowerIntegerWith slot l) (lowerIntegerWith slot r)
      (intType (commonInt (integerKind l) (integerKind r)))
  | .intUnary op a => .Eunop (unaryOperator op) (lowerIntegerWith slot a)
      (intType (unaryResultKind op (promoteInt (integerKind a))))
  | .intBit op l r => .Ebinop (bitOperator op) (lowerIntegerWith slot l) (lowerIntegerWith slot r)
      (intType (commonInt (integerKind l) (integerKind r)))
  | .intCompare op l r => .Ebinop (compareOp op) (lowerIntegerWith slot l) (lowerIntegerWith slot r) (intType .s32)
  | .intShift op l r => .Ebinop (shiftOperator op) (lowerIntegerWith slot l) (lowerIntegerWith slot r)
      (intType (promoteInt (integerKind l)))

theorem lowerIntegerWith_type {slot : Nat → IntKind → expr}
    (typed : ∀ i k, typeof (slot i k) = intType k) (t : IntTree) : typeof (lowerIntegerWith slot t) = intType (integerKind t) := by
  cases t with
  | intLit k => cases k <;> rfl
  | intSlot k i => exact typed i k
  | _ => rfl

def lowerInteger := lowerIntegerWith (fun i k => .Etempvar (tempId i) (intType k))

theorem lowerInteger_type (t : IntTree) : typeof (lowerInteger t) = intType (integerKind t) :=
  lowerIntegerWith_type (fun _ _ => rfl) t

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

def certifyInteger {bindings : Input → IntegerBindings} {value : Input → Int} {d : IntegerDecl}
    (a : CheckedInteger Γ bindings d value) :
    { code : expr // IntegerCorrect d a.term.expr bindings value code } := by
  refine ⟨lowerInteger a.term.tree, ⟨a.term, rfl, rfl, a.evaluates⟩, ?_, ?_⟩
  · rw [lowerInteger_type, IntegerTerm.tree_kind]
  · intro i
    have run := a.evaluates i
    exact ⟨run.range, observe_int run.range, fun matching => integer_exact run matching⟩

end LeanC.Native
