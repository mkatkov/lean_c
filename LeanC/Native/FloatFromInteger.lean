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

theorem ScalarRunIn.toFloat {P x z} (fmt : BinaryFloatFormat) (ty : typeof x = intType d.kind)
    (arg : ScalarRunIn P x (.integer d) (.integerResult z)) :
    ScalarRunIn P (floatCastCode fmt x) (.floating fmt) (.floatResult (integerObservation fmt z)) := by
  obtain ⟨range, run⟩ := arg
  refine ⟨_, integer_float_rep fmt range, ?_⟩
  intro ge e le m init
  apply cast_exact _ (run init)
  rw [ty]
  exact integer_float_cast _ range _

theorem ScalarRunIn.castInt {P x z} (k : IntKind) (ty : typeof x = intType d.kind)
    (arg : ScalarRunIn P x (.integer d) (.integerResult z)) :
    ScalarRunIn P (intCastCode k x) (.integer (.fixed k)) (.integerResult (convertInt k z)) := by
  obtain ⟨range, run⟩ := arg
  refine ⟨convert_range k _, ?_⟩
  intro ge e le m init
  apply cast_exact _ (run init)
  rw [ty]
  exact int_cast _ _ range _

/-- Lower every existing FloatTerm, preserving the original integer subtree,
including character bytes and the specialized I32-to-F32 cast witness. -/
def lowerFloatWith (slot : Nat → IntKind → expr) : {fmt : BinaryFloatFormat} → FloatTerm Γ fmt → expr
  | fmt, .literal a => floatConstant fmt a.bits
  | fmt, .fromInteger _ a => floatCastCode fmt (lowerIntegerWith slot a.tree)

theorem lowerFloatWith_type (slot) (t : FloatTerm Γ fmt) :
    typeof (lowerFloatWith slot t) = floatType fmt := by
  cases t with
  | literal => cases fmt <;> rfl
  | fromInteger => rfl

def lowerFloat (a : FloatTerm Γ fmt) := lowerFloatWith (fun i k => .Etempvar (tempId i) (intType k)) a

theorem lowerFloat_type (t : FloatTerm Γ fmt) : typeof (lowerFloat t) = floatType fmt :=
  lowerFloatWith_type _ t

variable {P : genv → env → temp_env → mem → Prop} {slot : Nat → IntKind → expr}
    {lookup : IntegerBindings}
    (typed : ∀ i k, typeof (slot i k) = intType k)
    (matching : ∀ {ge e le m}, P ge e le m → ∀ i k x, lookup i = some (k,x) →
      ExactValue ge e le m (slot i k) (intValue k x))
include typed matching in
theorem ScalarRunIn.integer {a : IntegerTerm Γ d} {z} (run : a.Evaluates lookup z) :
    ScalarRunIn P (lowerIntegerWith slot a.tree) (.integer d) (.integerResult z) :=
  ⟨run.range,fun init => integer_exact_with run typed (matching init)⟩

include typed matching in
theorem float_exact_with {a : FloatTerm Γ fmt} {v : FloatObservation} (run : a.Evaluates lookup v) :
    ScalarRunIn P (lowerFloatWith slot a) (.floating fmt) (.floatResult v) := by
  cases run with
  | literal a => exact ⟨a.bits, rfl, fun _ => float_constant_exact _ _ _ _ _ _⟩
  | fromInteger arg =>
    exact ScalarRunIn.toFloat fmt ((lowerIntegerWith_type typed _).trans (congrArg intType
      (IntegerTerm.tree_kind _))) (ScalarRunIn.integer typed matching arg)

theorem float_exact {a : FloatTerm Γ fmt} {v : FloatObservation}
    (run : a.Evaluates lookup v) :
    ∃ bits, FloatRep fmt v bits ∧ ∀ {le}, IntegerMatches lookup le → ∀ ge e m,
      ExactValue ge e le m (lowerFloat a) (floatValue fmt bits) := by
  obtain ⟨bits,rep,eval⟩ := float_exact_with (slot := fun i k => .Etempvar (tempId i) (intType k))
    (P := fun _ _ le _ => IntegerMatches lookup le) (fun _ _ => rfl)
    (fun init i k x found => temp_exact _ (init i k x found)) run
  exact ⟨bits,rep,fun init _ _ _ => eval init⟩

/-- Cast computed scalar integer results, including earlier floating-point
comparisons or truncations, without rebuilding a separate integer tree. -/
def ScalarIntegerCode.toFloat (fmt : BinaryFloatFormat)
    {a : CheckedScalarExpr Γ bindings (.integer d) f} (compiled : ScalarIntegerCode a) :
    FloatCode (a.toFloat fmt) :=
  ⟨floatCastCode fmt compiled.code,rfl,
    fun i => ScalarRunIn.toFloat fmt compiled.type_correct (compiled.evaluate i)⟩

def ScalarIntegerCode.cast (k : IntKind)
    {a : CheckedScalarExpr Γ bindings (.integer d) f} (compiled : ScalarIntegerCode a) :
    ScalarIntegerCode (a.intCast k) :=
  ⟨intCastCode k compiled.code,rfl,
    fun i => ScalarRunIn.castInt k compiled.type_correct (compiled.evaluate i)⟩

end LeanC.Native
