import LeanC.Native.FloatArithmetic
import LeanC.Native.FloatFromInteger
import LeanC.Native.FloatToInteger

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.FloatModel
open LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {Γ : Type u} [CContext Γ] {d : ScalarDecl}

def scalarExprType : ScalarDecl → Ctypes.type
  | .integer k => intType k.kind
  | .floating fmt => floatType fmt

/-- Structural lowering of the existing scalar term, including the explicit
common-format casts inserted by its constructors. No decoding is required. -/
def lowerScalarExpr : {d : ScalarDecl} → ScalarTerm Γ d → expr
  | _, .integer a => lowerInteger a.tree
  | _, .floating a => lowerFloat a
  | .floating fmt, .floatDivide l r =>
      .Ebinop .Odiv (lowerScalarExpr l) (lowerScalarExpr r) (floatType fmt)
  | .floating fmt, .floatRing op l r =>
      .Ebinop (ringOperator op) (lowerScalarExpr l) (lowerScalarExpr r) (floatType fmt)
  | _, .floatCompare op l r =>
      .Ebinop (compareOp op) (lowerScalarExpr l) (lowerScalarExpr r) (intType .s32)
  | .floating fmt, .floatNeg a => .Eunop .Oneg (lowerScalarExpr a) (floatType fmt)
  | _, .floatNot a => .Eunop .Onotbool (lowerScalarExpr a) (intType .s32)
  | _, .intCast k a | _, .fromFloat k a => .Ecast (lowerScalarExpr a) (intType k)
  | _, .floatCast fmt a | _, .fromInteger fmt a => .Ecast (lowerScalarExpr a) (floatType fmt)

theorem lowerScalarExpr_type (a : ScalarTerm Γ d) : typeof (lowerScalarExpr a) = scalarExprType d := by
  cases a with
  | integer a => rw [lowerScalarExpr, lowerInteger_type, a.tree_kind]; rfl
  | floating a => exact lowerFloat_type a
  | _ => rfl

/-- An integer has a range proof and a fixed register representation. A
floating result has one bit pattern for the input, including for NaNs.
The code has exactly that result in every matching Clight environment. -/
def ScalarRun (lookup : IntegerBindings) (code : expr) : ScalarDecl → ScalarObservation → Prop
  | .integer k, .integerResult z => InRange k.kind z ∧
      ∀ {le}, IntegerMatches lookup le → ∀ ge e m, ExactValue ge e le m code (intValue k.kind z)
  | .floating fmt, .floatResult x => ∃ bits, FloatRep fmt x bits ∧
      ∀ {le}, IntegerMatches lookup le → ∀ ge e m, ExactValue ge e le m code (floatValue fmt bits)
  | _, _ => False

/-- Induction on a source derivation for an arbitrary input. A cast out of
a floating format obtains its definedness from the original source proof. -/
theorem scalar_expr_exact {lookup : IntegerBindings} {a : ScalarTerm Γ d} {v : ScalarObservation}
    (run : a.Evaluates .x86_64 lookup v) : ScalarRun lookup (lowerScalarExpr a) d v := by
  induction run with
  | integer h => exact ⟨h.range, fun init => integer_exact h init⟩
  | floating h => exact float_exact h
  | floatRing op _ _ il ir =>
    obtain ⟨l, hl, left⟩ := il
    obtain ⟨r, hr, right⟩ := ir
    refine ⟨_, hl.arithmetic op hr, ?_⟩
    intro le init ge e m
    rw [lowerScalarExpr]
    apply binary_exact _ (left init ge e m) (right init ge e m)
    rw [lowerScalarExpr_type, lowerScalarExpr_type]
    exact float_arithmetic _ _ op _ _ _
  | floatDivide _ _ il ir =>
    obtain ⟨l, hl, left⟩ := il
    obtain ⟨r, hr, right⟩ := ir
    refine ⟨_, hl.divide hr, ?_⟩
    intro le init ge e m
    rw [lowerScalarExpr]
    apply binary_exact _ (left init ge e m) (right init ge e m)
    rw [lowerScalarExpr_type, lowerScalarExpr_type]
    exact float_division _ _ _ _ _
  | floatCompare op _ _ il ir =>
    obtain ⟨l, hl, left⟩ := il
    obtain ⟨r, hr, right⟩ := ir
    refine ⟨?_, ?_⟩
    · change InRange .s32 (truthInt _)
      unfold truthInt
      split <;> decide
    intro le init ge e m
    rw [lowerScalarExpr]
    apply binary_exact _ (left init ge e m) (right init ge e m)
    rw [lowerScalarExpr_type, lowerScalarExpr_type]
    exact float_comparison _ _ op hl hr
  | @floatNeg v fmt a _ ih =>
    obtain ⟨_, hx, arg⟩ := ih
    refine ⟨_, hx.neg, ?_⟩
    intro le init ge e m
    rw [lowerScalarExpr]
    apply unary_exact _ (arg init ge e m)
    rw [lowerScalarExpr_type]
    cases fmt <;> rfl
  | @floatNot v fmt a _ ih =>
    obtain ⟨_, hx, arg⟩ := ih
    refine ⟨?_, ?_⟩
    · change InRange .s32 (truthInt _)
      unfold truthInt
      split <;> decide
    intro le init ge e m
    rw [lowerScalarExpr]
    apply unary_exact _ (arg init ge e m)
    rw [lowerScalarExpr_type]
    change Cop.sem_notbool _ (floatType fmt) _ = some (intValue .s32 (notFloat fmt v))
    rw [Cop.sem_notbool, float_truth hx, notFloat]
    cases classIsZero (observationClass fmt v) <;> rfl
  | intCast k _ ih =>
    refine ⟨convert_range k _, ?_⟩
    intro le init ge e m
    rw [lowerScalarExpr]
    apply cast_exact _ (ih.2 init ge e m)
    rw [lowerScalarExpr_type]
    exact int_cast _ k ih.1 _
  | fromInteger fmt _ ih =>
    refine ⟨_, integer_float_rep fmt ih.1, ?_⟩
    intro le init ge e m
    rw [lowerScalarExpr]
    apply cast_exact _ (ih.2 init ge e m)
    rw [lowerScalarExpr_type]
    exact integer_float_cast _ ih.1 _
  | floatCast fmt _ ih =>
    obtain ⟨_, hx, arg⟩ := ih
    refine ⟨_, hx.change fmt, ?_⟩
    intro le init ge e m
    rw [lowerScalarExpr]
    apply cast_exact _ (arg init ge e m)
    rw [lowerScalarExpr_type]
    exact float_format_cast _ _ _ _
  | fromFloat k _ defined ih =>
    obtain ⟨_, hx, arg⟩ := ih
    refine ⟨?_, ?_⟩
    · obtain ⟨_, _, _, eq⟩ := floatToInt_some.mp defined
      rw [← eq]
      exact convert_range _ _
    intro le init ge e m
    rw [lowerScalarExpr]
    apply cast_exact _ (arg init ge e m)
    rw [lowerScalarExpr_type, scalarExprType, float_to_int k hx, defined]
    rfl

open CompCert4Lean.Common.Values (val)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps

def ScalarResult : ScalarDecl → ScalarObservation → val → Prop
  | .integer k, .integerResult z, v =>
      InRange k.kind z ∧ v = intValue k.kind z ∧ observeInt k.kind v = some z
  | .floating fmt, .floatResult x, v =>
      ∃ bits, FloatRep fmt x bits ∧ observeFloat fmt v = some bits
  | _, _, _ => False

theorem ScalarRun.result {lookup code obs} (h : ScalarRun lookup code d obs) :
    ∃ v, ScalarResult d obs v ∧ ∀ {le}, IntegerMatches lookup le → ∀ ge e m, ExactValue ge e le m code v := by
  cases d <;> cases obs <;> simp only [ScalarRun] at h
  · exact ⟨_, ⟨h.1, rfl, observe_int h.1⟩, h.2⟩
  · obtain ⟨bits, rep, run⟩ := h
    exact ⟨_, ⟨bits, rep, observe_float.mpr rfl⟩, run⟩

variable {Input : Type v} {bindings : Input → IntegerBindings} {value : Input → d.Value}

/-- The source expression, derivation, lowering and result refer to the same
typed term. The declared domain and generated code are fixed across inputs. -/
structure ScalarExprCorrect (d : ScalarDecl) (source : CExpr Γ d.type)
    (bindings : Input → IntegerBindings) (value : Input → d.Value) (code : expr) : Prop where
  source_term : ∃ a : ScalarTerm Γ d, a.expr = source ∧ lowerScalarExpr a = code ∧
    ∀ i, a.Evaluates .x86_64 (bindings i) (d.observe (value i))
  type_correct : typeof code = scalarExprType d
  evaluate : ∀ i, ScalarRun (bindings i) code d (d.observe (value i))

/-- A subterm of a larger operation can be used under that operation's
source proof. This lemma proves the exact lowering of the operand. -/
theorem scalar_expr_lowering (a : CheckedScalarExpr Γ bindings d value .x86_64) :
    ScalarExprCorrect d a.term.expr bindings value (lowerScalarExpr a.term) :=
  ⟨⟨a.term, rfl, rfl, a.evaluates⟩,lowerScalarExpr_type _,fun i => scalar_expr_exact (a.evaluates i)⟩

/-- A standalone expression requires its own inhabited domain and budget
proof. Its compiled expression uses only slots declared in the source. -/
def certifyScalarExpr {scope : List Type} {ctx : ScopedDraft scope}
    (a : CheckedScalarExpr (ScopedDraft scope) bindings d value .x86_64)
    (ready : a.Prepared ctx) :
    { code : expr // a.Prepared ctx ∧ code = lowerScalarExpr a.term ∧
      ScalarExprCorrect d a.term.expr (fun i => (bindings i).inScope scope) value code } :=
  ⟨lowerScalarExpr a.term,ready,rfl,scalar_expr_lowering a.inScope⟩

/-- The integer and floating fragments have the same admission rule and
the same compiler as their embeddings into the scalar language. -/
abbrev certifyInteger {scope : List Type} {ctx : ScopedDraft scope}
    {k : IntegerDecl} {f : Input → Int}
    (a : CheckedInteger (ScopedDraft scope) bindings k f) (ready : a.scalar.Prepared ctx) :=
  certifyScalarExpr a.scalar ready

abbrev certifyFloat {scope : List Type} {ctx : ScopedDraft scope}
    {fmt : BinaryFloatFormat} {f : Input → FloatObservation}
    (a : CheckedFloat (ScopedDraft scope) bindings fmt f) (ready : a.scalar.Prepared ctx) :=
  certifyScalarExpr a.scalar ready

abbrev certifyFloatLiteral {scope : List Type} {ctx : ScopedDraft scope}
    {fmt : BinaryFloatFormat} (a : FloatLiteral fmt)
    (ready : (a.checked (env := bindings)).scalar.Prepared ctx) :=
  certifyFloat a.checked ready

theorem certified_literal_bits {scope : List Type} {ctx : ScopedDraft scope}
    {fmt : BinaryFloatFormat} (a : FloatLiteral fmt)
    (ready : (a.checked (env := bindings)).scalar.Prepared ctx) :
    FloatLiteralCorrect (fmt := fmt) (a.expr (ScopedDraft scope)) a.bits
      (certifyFloatLiteral a ready).val :=
  float_literal_coverage _ _ _

/-- For each admitted input one value works in every matching state.
Assigning it to a temporary takes a single silent step with unchanged memory. -/
theorem ScalarExprCorrect.execute {source : CExpr Γ d.type} {code : expr}
    (cert : ScalarExprCorrect d source bindings value code) (i : Input) :
    ∃ v, ScalarResult d (d.observe (value i)) v ∧
      ∀ {le}, IntegerMatches (bindings i) le → ∀ ge e m,
        ExactValue ge e le m code v ∧ ∀ (xi : ExternalCalls) f dst k tr next,
          step1 xi ge (.State f (.Sset dst code) k e le m) tr next ↔
            tr = E0 ∧ next = .State f .Sskip k e (PTree.set dst v le) m := by
  obtain ⟨v, result, run⟩ := (cert.evaluate i).result
  refine ⟨v, result, ?_⟩
  intro le init ge e m
  exact ⟨run init ge e m, (run init ge e m).step_set⟩

/-- The compositional interfaces can consume any certified scalar result. -/
def FloatCode.ofScalar {fmt : BinaryFloatFormat} {f : Input → FloatObservation}
    (a : CheckedScalarExpr Γ bindings (.floating fmt) f) : FloatCode a :=
  ⟨lowerScalarExpr a.term, (scalar_expr_lowering a).type_correct, (scalar_expr_lowering a).evaluate⟩

def ScalarIntegerCode.ofScalar {k : IntegerDecl} {f : Input → Int}
    (a : CheckedScalarExpr Γ bindings (.integer k) f) : ScalarIntegerCode a :=
  ⟨lowerScalarExpr a.term, (scalar_expr_lowering a).type_correct, (scalar_expr_lowering a).evaluate⟩

end LeanC.Native
