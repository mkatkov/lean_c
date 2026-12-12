import LeanC.Native.FloatIntegerRound
import LeanC.Native.FloatUnary

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.FloatModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq.IEEE754
open CompCert4Lean.Lib
attribute [local instance] Binary.binary64_normalize_certificate_proof Binary.binary32_normalize_certificate_proof

open FloatRound (pack normalize)

def integerBits (fmt : BinaryFloatFormat) (x : Int) := pack fmt (normalize fmt x 0 false)

theorem integer_float_rep (fmt : BinaryFloatFormat) {k : IntKind} {x : Int} (h : InRange k x) :
    FloatRep fmt (integerObservation fmt x) (integerBits fmt x) := by
  have limit : x.natAbs < 18446744073709551616 := by
    cases k <;> simp only [InRange, lowerBound, span] at h <;> omega
  have result := FloatRound.integer_round fmt x limit
  have sign : (if x = 0 then false else decide (x < 0)) = decide (x < 0) := by
    split
    next eq => subst x; rfl
    next => rfl
  change observationClass fmt (integerObservation fmt x) = decodeBits fmt (integerBits fmt x).toNat ∧
    truncateClass (decodeBits fmt (integerBits fmt x).toNat) = some (roundInteger fmt x)
  rw [integerBits, FloatRound.normalized_bits, sign]
  exact result

private def portInteger (fmt : BinaryFloatFormat) (n : Z) :=
  floatValue fmt (pack fmt (IEEE754_extra.BofZ
    (prec := FloatRound.precision fmt) (emax := FloatRound.emax fmt) n))

theorem integer_float_cast (fmt : BinaryFloatFormat) {k : IntKind} {x : Int}
    (h : InRange k x) (m : mem) :
    Cop.sem_cast (intValue k x) (intType k) (floatType fmt) m =
      some (floatValue fmt (integerBits fmt x)) := by
  change _ = some (portInteger fmt (zOfInt x))
  cases k with
  | s8 | s16 | s32 =>
    simp only [InRange, lowerBound, span] at h
    rw [← signed_word (x := x) (by unfold Fits; omega)]
    cases fmt <;> rfl
  | u8 | u16 | u32 =>
    simp only [InRange, lowerBound, span] at h
    rw [← unsigned_word (x := x) (by omega)]
    cases fmt <;> rfl
  | s64 => rw [← signed_long h]; cases fmt <;> rfl
  | u64 => rw [← unsigned_long h]; cases fmt <;> rfl

variable {Γ : Type u} [CContext Γ] {Input : Type v} {bindings : Input → IntegerBindings}
  {fmt : BinaryFloatFormat} {d : IntegerDecl} {f : Input → Int}

/-- Lower every existing FloatTerm, preserving the original integer subtree,
including character bytes and the specialized I32-to-F32 cast witness. -/
def lowerFloat : {fmt : BinaryFloatFormat} → FloatTerm Γ fmt → expr
  | fmt, .literal a => floatConstant fmt a.bits
  | fmt, .fromInteger _ a => .Ecast (lowerInteger a.tree) (floatType fmt)

theorem lowerFloat_type (t : FloatTerm Γ fmt) : typeof (lowerFloat t) = floatType fmt := by
  cases t with
  | literal => cases fmt <;> rfl
  | fromInteger => rfl

theorem float_exact {env : IntegerBindings} {a : FloatTerm Γ fmt} {v : FloatObservation}
    (run : a.Evaluates env v) :
    ∃ bits, FloatRep fmt v bits ∧ ∀ {le}, IntegerMatches env le → ∀ ge e m,
      ExactValue ge e le m (lowerFloat a) (floatValue fmt bits) := by
  cases run with
  | literal a => exact ⟨a.bits, rfl, fun {_} _ ge e m => float_constant_exact _ _ ge e _ m⟩
  | fromInteger arg =>
    refine ⟨_, integer_float_rep fmt arg.range, ?_⟩
    intro le init ge e m
    rw [lowerFloat]
    apply cast_exact _ (integer_exact arg init ge e m)
    rw [lowerInteger_type, IntegerTerm.tree_kind]
    exact integer_float_cast _ arg.range _

def certifyFloat {value : Input → FloatObservation} (a : CheckedFloat Γ bindings fmt value) :
    FloatCode a.scalar :=
  ⟨lowerFloat a.term, lowerFloat_type _, fun i => float_exact (a.evaluates i)⟩

/-- Cast computed scalar integer results, including earlier floating-point
comparisons or truncations, without rebuilding a separate integer tree. -/
def ScalarIntegerCode.toFloat (fmt : BinaryFloatFormat)
    {a : CheckedScalarExpr Γ bindings (.integer d) f} (compiled : ScalarIntegerCode a) :
    FloatCode (a.toFloat fmt) := by
  refine ⟨.Ecast compiled.code (floatType fmt), rfl, ?_⟩
  intro i
  obtain ⟨range, operand⟩ := compiled.evaluate i
  refine ⟨_, integer_float_rep fmt range, ?_⟩
  intro le init ge e m
  apply cast_exact _ (operand init ge e m)
  rw [compiled.type_correct]
  exact integer_float_cast _ range _

def ScalarIntegerCode.cast (k : IntKind)
    {a : CheckedScalarExpr Γ bindings (.integer d) f} (compiled : ScalarIntegerCode a) :
    ScalarIntegerCode (a.intCast k) := by
  refine ⟨.Ecast compiled.code (intType k), rfl, ?_⟩
  intro i
  obtain ⟨range, operand⟩ := compiled.evaluate i
  refine ⟨convert_range k _, ?_⟩
  intro le init ge e m
  apply cast_exact _ (operand init ge e m)
  rw [compiled.type_correct]
  exact int_cast _ _ range _

end LeanC.Native
