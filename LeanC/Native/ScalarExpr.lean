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

open CompCert4Lean.Common.Memory (mem)

/-- Both pure trees and stored calls use the same operator, result type
and value proof once their operands have the required precision. -/
def floatBinaryCode {fmt} (op : BinaryFloat fmt d) (l r : expr) : expr :=
  match op with
  | .ring f => .Ebinop (ringOperator f) l r (floatType fmt)
  | .divide => .Ebinop .Odiv l r (floatType fmt)
  | .compare f => floatCompareCode f l r

theorem floatBinaryCode_type {fmt} (op : BinaryFloat fmt d) (l r : expr) :
    typeof (floatBinaryCode op l r) = scalarExprType d := by
  cases op <;> rfl

theorem ScalarRunIn.floatBinary {fmt P l r x y} (op : BinaryFloat fmt d)
    (lt : typeof l = floatType fmt) (rt : typeof r = floatType fmt)
    (left : ScalarRunIn P l (.floating fmt) (.floatResult x))
    (right : ScalarRunIn P r (.floating fmt) (.floatResult y)) :
    ScalarRunIn P (floatBinaryCode op l r) d (d.observe (op.value x y)) := by
  cases op with
  | compare f => exact ScalarRunIn.compare f lt rt left right
  | ring f =>
    obtain ⟨_, hl, lhs⟩ := left
    obtain ⟨_, hr, rhs⟩ := right
    refine ⟨_, hl.arithmetic f hr, ?_⟩
    intro ge e le m init
    apply binary_exact _ (lhs init) (rhs init)
    rw [lt,rt]
    exact float_arithmetic _ _ f _ _ _
  | divide =>
    obtain ⟨_, hl, lhs⟩ := left
    obtain ⟨_, hr, rhs⟩ := right
    refine ⟨_, hl.divide hr, ?_⟩
    intro ge e le m init
    apply binary_exact _ (lhs init) (rhs init)
    rw [lt,rt]
    exact float_division _ _ _ _ _

open CompCert4Lean.Common.AST (ident)

def localPlace (id : ident) (ty : Ctypes.type) := expr.Evar id ty

def indirectPlace (p : expr) (ty : Ctypes.type) := expr.Ederef p ty

/-- The slot convention is the only difference between scalar computations
over caller temporaries and computations over parameters in a function frame. -/
def lowerScalarExprWith {ds} (slot : Nat → IntKind → expr) : {d : ScalarDecl} → ScalarTerm Γ ds d → expr
  | d, .parameter j _ _ => localPlace (tempId j.val) (scalarExprType d)
  | _, .integer a => lowerIntegerWith slot a.tree
  | _, .floating a => lowerFloatWith slot a
  | .floating fmt, .floatDivide l r =>
      floatBinaryCode (fmt := fmt) .divide (lowerScalarExprWith slot l) (lowerScalarExprWith slot r)
  | .floating fmt, .floatRing op l r =>
      floatBinaryCode (fmt := fmt) (.ring op) (lowerScalarExprWith slot l) (lowerScalarExprWith slot r)
  | _, .floatCompare op (fmt := fmt) l r =>
      floatBinaryCode (fmt := fmt) (.compare op) (lowerScalarExprWith slot l) (lowerScalarExprWith slot r)
  | .floating fmt, .floatNeg a => floatNegCode fmt (lowerScalarExprWith slot a)
  | _, .floatNot a => floatNotCode (lowerScalarExprWith slot a)
  | _, .intCast k a | _, .fromFloat k a => intCastCode k (lowerScalarExprWith slot a)
  | _, .floatCast fmt a | _, .fromInteger fmt a => floatCastCode fmt (lowerScalarExprWith slot a)

theorem lower_binary_float (slot : Nat → IntKind → expr) {fmt} (op : BinaryFloat fmt d)
    (l r : ScalarTerm Γ [] (.floating fmt)) :
    lowerScalarExprWith slot (op.term l r) =
      floatBinaryCode op (lowerScalarExprWith slot l) (lowerScalarExprWith slot r) := by
  cases op <;> rfl

def lowerScalarExpr (a : ScalarTerm Γ [] d) :=
  lowerScalarExprWith (fun i k => .Etempvar (tempId i) (intType k)) a

theorem lowerScalarExprWith_type {ds} {slot : Nat → IntKind → expr}
    (typed : ∀ i k, typeof (slot i k) = intType k) (a : ScalarTerm Γ ds d) :
    typeof (lowerScalarExprWith slot a) = scalarExprType d := by
  cases a with
  | integer a => rw [lowerScalarExprWith, lowerIntegerWith_type typed, a.tree_kind]; rfl
  | floating a => exact lowerFloatWith_type slot a
  | _ => rfl

theorem lowerScalarExpr_type (a : ScalarTerm Γ [] d) : typeof (lowerScalarExpr a) = scalarExprType d :=
  lowerScalarExprWith_type (fun _ _ => rfl) a

/-- The entry condition can describe temporaries, parameters, or any other
implementation that supplies the same declared slot values in every state. -/
theorem scalar_expr_exact_in {lookup : IntegerBindings} {ds} {args : ScalarDecl.Arguments ds}
    {a : ScalarTerm Γ ds d} {v : ScalarObservation}
    {P : genv → env → temp_env → mem → Prop} {slot : Nat → IntKind → expr}
    (typed : ∀ i k, typeof (slot i k) = intType k)
    (matching : ∀ {ge e le m}, P ge e le m → ∀ i k x, lookup i = some (k,x) →
      ExactValue ge e le m (slot i k) (intValue k x))
    (read : ∀ j : Fin ds.length, ScalarRunIn P (localPlace (tempId j.val) (scalarExprType (ds.get j)))
      (ds.get j) ((ds.get j).observe ((ds.get j).inputValue (args j))))
    (run : a.EvaluatesIn .x86_64 lookup args v) : ScalarRunIn P (lowerScalarExprWith slot a) d v := by
  induction run with
  | @parameter d j kind _ obs eq =>
    subst d obs
    exact read j
  | integer h => exact ScalarRunIn.integer typed matching h
  | floating h => exact float_exact_with typed matching h
  | floatRing op _ _ il ir =>
    exact ScalarRunIn.floatBinary (.ring op) (lowerScalarExprWith_type typed _) (lowerScalarExprWith_type typed _) il ir
  | floatDivide _ _ il ir =>
    exact ScalarRunIn.floatBinary .divide (lowerScalarExprWith_type typed _) (lowerScalarExprWith_type typed _) il ir
  | floatCompare op _ _ il ir =>
    exact ScalarRunIn.floatBinary (.compare op) (lowerScalarExprWith_type typed _) (lowerScalarExprWith_type typed _) il ir
  | floatNeg _ ih => exact ScalarRunIn.neg (lowerScalarExprWith_type typed _) ih
  | floatNot _ ih => exact ScalarRunIn.logicalNot (lowerScalarExprWith_type typed _) ih
  | intCast k _ ih => exact ScalarRunIn.castInt k (lowerScalarExprWith_type typed _) ih
  | fromInteger fmt _ ih => exact ScalarRunIn.toFloat fmt (lowerScalarExprWith_type typed _) ih
  | floatCast fmt _ ih => exact ScalarRunIn.castFloat fmt (lowerScalarExprWith_type typed _) ih
  | fromFloat k _ defined ih => exact ScalarRunIn.toInteger k (lowerScalarExprWith_type typed _) ih defined

theorem scalar_expr_exact_with {lookup : IntegerBindings} {a : ScalarTerm Γ [] d} {v : ScalarObservation}
    {P : genv → env → temp_env → mem → Prop} {slot : Nat → IntKind → expr}
    (typed : ∀ i k, typeof (slot i k) = intType k)
    (matching : ∀ {ge e le m}, P ge e le m → ∀ i k x, lookup i = some (k,x) →
      ExactValue ge e le m (slot i k) (intValue k x))
    (run : a.Evaluates .x86_64 lookup v) : ScalarRunIn P (lowerScalarExprWith slot a) d v :=
  scalar_expr_exact_in typed matching (fun j => Fin.elim0 j) run

theorem scalar_expr_exact {lookup : IntegerBindings} {a : ScalarTerm Γ [] d} {v : ScalarObservation}
    (run : a.Evaluates .x86_64 lookup v) : ScalarRun lookup (lowerScalarExpr a) d v :=
  scalar_expr_exact_with (fun _ _ => rfl)
    (fun init i k x found => temp_exact _ (init i k x found)) run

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

theorem ScalarRunIn.observed {P code obs} (h : ScalarRunIn P code d obs) :
    ∃ v, ScalarResult d obs v ∧ ∀ {ge e le m}, P ge e le m → ExactValue ge e le m code v := by
  cases d <;> cases obs <;> simp only [ScalarRunIn] at h
  · exact ⟨_, ⟨h.1, rfl, observe_int h.1⟩, h.2⟩
  · obtain ⟨bits, rep, run⟩ := h
    exact ⟨_, ⟨bits, rep, observe_float.mpr rfl⟩, run⟩

/-- A concrete frame gives existence and uniqueness of the actual Clight
result. The matching condition is witnessed here, even for an empty scope. -/
theorem scalar_expr_at {lookup : IntegerBindings} {a : ScalarTerm Γ [] d} {obs}
    {slot : Nat → IntKind → expr} {ge e le m}
    (run : a.Evaluates .x86_64 lookup obs)
    (typed : ∀ i k, typeof (slot i k) = intType k)
    (matching : ∀ i k x, lookup i = some (k,x) → ExactValue ge e le m (slot i k) (intValue k x)) :
    ∃ v, ScalarResult d obs v ∧ ExactValue ge e le m (lowerScalarExprWith slot a) v := by
  obtain ⟨v,rep,ev⟩ := (scalar_expr_exact_with
    (P := fun g e le m => ∀ i k x, lookup i = some (k,x) → ExactValue g e le m (slot i k) (intValue k x))
    typed (fun h => h) run).observed
  exact ⟨v,rep,ev matching⟩

theorem ScalarRun.result {lookup code obs} (h : ScalarRun lookup code d obs) :
    ∃ v, ScalarResult d obs v ∧ ∀ {le}, IntegerMatches lookup le → ∀ ge e m, ExactValue ge e le m code v := by
  obtain ⟨v,rep,run⟩ := h.observed
  exact ⟨v,rep,fun init _ _ _ => run init⟩

variable {Input : Type v} {bindings : Input → IntegerBindings} {value : Input → d.Value}

/-- The source expression, derivation, lowering and result refer to the same
typed term. The declared domain and generated code are fixed across inputs. -/
structure ScalarExprCorrect (d : ScalarDecl) (source : CExpr Γ d.type)
    (bindings : Input → IntegerBindings) (value : Input → d.Value) (code : expr) : Prop where
  source_term : ∃ a : ScalarTerm Γ [] d, a.expr = source ∧ lowerScalarExpr a = code ∧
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

/-- A slot convention affects only positions with a typed reference.
This includes characters and integer leaves under floating operations. -/
theorem integer_slots_congr {j : IntegerDecl} (a : IntegerTerm Γ j)
    {left right : Nat → IntKind → expr}
    (same : ∀ (k : IntegerDecl) (ref : CVarRef Γ k.type),
      left ref.toNat k.kind = right ref.toNat k.kind) :
    lowerIntegerWith left a.tree = lowerIntegerWith right a.tree := by
  induction a with
  | temp ref => exact same _ ref
  | literal | character => rfl
  | cast _ _ ih | unary _ _ _ _ ih => simp only [IntegerTerm.tree,lowerIntegerWith,ih]
  | ring _ _ _ _ _ l r | division _ _ _ _ _ l r | bitwise _ _ _ _ _ l r
  | compare _ _ _ _ _ l r | shift _ _ _ _ _ _ l r =>
    simp only [IntegerTerm.tree,lowerIntegerWith,l,r]

theorem scalar_slots_congr {ds} (a : ScalarTerm Γ ds d)
    {left right : Nat → IntKind → expr}
    (same : ∀ (k : IntegerDecl) (ref : CVarRef Γ k.type),
      left ref.toNat k.kind = right ref.toNat k.kind) :
    lowerScalarExprWith left a = lowerScalarExprWith right a := by
  induction a with
  | parameter => rfl
  | integer t => exact integer_slots_congr t same
  | floating t =>
    cases t with
    | literal => rfl
    | fromInteger t => exact congrArg (floatCastCode _) (integer_slots_congr t same)
  | floatNeg _ ih | floatNot _ ih | intCast _ _ ih | floatCast _ _ ih
  | fromInteger _ _ ih | fromFloat _ _ ih => simp only [lowerScalarExprWith,ih]
  | floatRing _ _ _ l r | floatDivide _ _ l r | floatCompare _ _ _ l r =>
    simp only [lowerScalarExprWith,l,r]

theorem closed_scalar_slots (a : ScalarTerm DraftCtx [] d) (slot : Nat → IntKind → expr) :
    lowerScalarExprWith slot a = lowerScalarExpr a :=
  scalar_slots_congr a fun _ ref => ref.no_empty.elim

end LeanC.Native
