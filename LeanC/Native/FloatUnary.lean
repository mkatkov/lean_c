import LeanC.Native.FloatDecode
import LeanC.Native.Integer
import LeanC.Clight.ScalarExpr

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.FloatModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Cfrontend
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {fmt : BinaryFloatFormat}

/-- The port negates a floating value by toggling only its sign bit. -/
def flipSign (fmt : BinaryFloatFormat) (bits : BitVec fmt.width) : BitVec fmt.width :=
  bits ^^^ BitVec.ofNat fmt.width (2 ^ (fmt.width - 1))

private theorem xor_high (n x : Nat) (h : x < 2^(n+1)) :
    x ^^^ 2^n = (if 2^n ≤ x then 0 else 2^n) + x % 2^n := by
  have pos : 0 < 2^n := Nat.pow_pos (by decide)
  have eq := Nat.mod_add_div (x ^^^ 2^n) (2^n)
  rw [Nat.xor_div_two_pow, Nat.xor_mod_two_pow, Nat.mod_self, Nat.xor_zero,
    Nat.div_self pos] at eq
  rw [← eq]
  rw [Nat.pow_succ] at h
  split
  · rw [show x / 2^n = 1 from by
          apply Nat.div_eq_of_lt_le <;> omega, Nat.xor_self]
    omega
  · rw [Nat.div_eq_of_lt (by omega), Nat.zero_xor]
    omega

private theorem neg_fields (fmt : BinaryFloatFormat) (sign : Bool) (m e : Int) :
    negClass (decodeFields fmt sign m e) = decodeFields fmt (!sign) m e := by
  unfold decodeFields
  split <;> repeat' first | rfl | split

private theorem encode_fields (fmt : BinaryFloatFormat) (sign : Bool) (m e : Int)
    (lo : 0 ≤ m) (hi : m < fractionSpan fmt) :
    encodeClass fmt (decodeFields fmt sign m e) = fieldBits fmt sign m e := by
  change encodeClass fmt (if decide (e = 0) then
      if decide (m = 0) then .ieeeZero sign else .ieeeFinite sign m (leastExponent fmt)
    else if decide (e = exponentSpan fmt - 1) then
      if decide (m = 0) then .ieeeInfinity sign else .ieeeNaN sign m
    else .ieeeFinite sign (m + fractionSpan fmt) (e + leastExponent fmt - 1)) = _
  simp only [decide_eq_true_eq]
  split
  · subst e
    split
    · subst m; rfl
    · exact ite_eq_left (decide_eq_true hi)
  · split
    · subst e
      split
      · subst m; rfl
      · rfl
    · simp only [encodeClass]
      split
      next lt =>
        change decide (m + fractionSpan fmt < fractionSpan fmt) = true at lt
        simp only [decide_eq_true_eq] at lt
        omega
      next =>
        congr 1
        · change m + fractionSpan fmt - fractionSpan fmt = m
          omega
        · change e + leastExponent fmt - 1 - leastExponent fmt + 1 = e
          omega

/-- Decoding a register and encoding its fields preserves every bit. -/
theorem encode_decode (fmt : BinaryFloatFormat) (bits : BitVec fmt.width) :
    encodeClass fmt (decodeBits fmt bits.toNat) = bits.toNat := by
  have fpos : 0 < fractionSpan fmt := by cases fmt <;> decide
  have epos : 0 < exponentSpan fmt := by cases fmt <;> decide
  have bound := bits.isLt
  unfold decodeBits
  rw [encode_fields]
  · let x : Int := bits.toNat
    let f := fractionSpan fmt
    let e := exponentSpan fmt
    change ((if decide (f * e ≤ x) then e else 0) + ((x.fdiv f).fmod e)) * f + x.fmod f = x
    rw [Int.fmod_eq_emod_of_nonneg _ (Int.le_of_lt epos), Int.fdiv_eq_ediv_of_nonneg _ (Int.le_of_lt fpos),
      Int.fmod_eq_emod_of_nonneg _ (Int.le_of_lt fpos)]
    have quot := Int.emod_add_mul_ediv (x / f) e
    rw [Int.ediv_ediv_of_nonneg (Int.le_of_lt fpos)] at quot
    by_cases sign : f * e ≤ x
    · rw [ite_eq_left (decide_eq_true sign)]
      simp only [x, f, e] at quot sign ⊢
      cases fmt <;> simp only [fractionSpan, exponentSpan, BinaryFloatFormat.width] at bound quot sign ⊢ <;> omega
    · rw [ite_eq_right (fun h => sign (of_decide_eq_true h))]
      simp only [x, f, e] at quot sign ⊢
      cases fmt <;> simp only [fractionSpan, exponentSpan, BinaryFloatFormat.width] at bound quot sign ⊢ <;> omega
  · exact Int.fmod_nonneg_of_pos _ fpos
  · exact Int.fmod_lt_of_pos _ fpos

/-- The source decoder and encoder implement the bit-vector operation even
for subnormals, signed zeros, infinities and signaling NaNs. -/
theorem float_neg_bits (fmt : BinaryFloatFormat) (bits : BitVec fmt.width) :
    encodeClass fmt (negClass (decodeBits fmt bits.toNat)) = (flipSign fmt bits).toNat := by
  have fpos : 0 < fractionSpan fmt := by cases fmt <;> decide
  have epos : 0 < exponentSpan fmt := by cases fmt <;> decide
  have bound : bits.toNat < 2 ^ (fmt.width - 1 + 1) := by
    cases fmt <;> exact bits.isLt
  have high : 2 ^ (fmt.width - 1) < 2 ^ fmt.width := by cases fmt <;> decide
  unfold decodeBits flipSign
  rw [neg_fields, encode_fields, BitVec.toNat_xor, BitVec.toNat_ofNat, Nat.mod_eq_of_lt high,
    xor_high _ _ bound]
  · let x : Int := bits.toNat
    let f := fractionSpan fmt
    let e := exponentSpan fmt
    change ((if !(decide (f * e ≤ x)) then e else 0) + ((x.fdiv f).fmod e)) * f + x.fmod f = _
    rw [Int.fmod_eq_emod_of_nonneg _ (Int.le_of_lt epos), Int.fdiv_eq_ediv_of_nonneg _ (Int.le_of_lt fpos),
      Int.fmod_eq_emod_of_nonneg _ (Int.le_of_lt fpos)]
    have quot := Int.emod_add_mul_ediv (x / f) e
    rw [Int.ediv_ediv_of_nonneg (Int.le_of_lt fpos)] at quot
    rw [Int.natCast_add, Int.natCast_emod]
    have eq : decide (f * e ≤ x) = decide (2 ^ (fmt.width - 1) ≤ bits.toNat) := by
      apply decide_eq_decide.mpr
      unfold x f e
      cases fmt <;> simp only [fractionSpan, exponentSpan, BinaryFloatFormat.width] <;> omega
    rw [eq]
    unfold x f e at quot ⊢
    by_cases set : 2 ^ (fmt.width - 1) ≤ bits.toNat
    · rw [ite_eq_left set, decide_eq_true set]
      cases fmt <;> simp [fractionSpan, exponentSpan, BinaryFloatFormat.width] at quot ⊢ <;> omega
    · rw [ite_eq_right set, decide_eq_false set]
      cases fmt <;> simp [fractionSpan, exponentSpan, BinaryFloatFormat.width] at quot ⊢ <;> omega
  · rw [Model.zmod, Int.fmod_eq_emod_of_nonneg _ (Int.le_of_lt fpos)]
    exact Int.emod_nonneg _ (by omega)
  · rw [Model.zmod, Int.fmod_eq_emod_of_nonneg _ (Int.le_of_lt fpos)]
    exact Int.emod_lt_of_pos _ fpos

/-- Match a computed floating result to the source semantics. An explicit
bit pattern must agree in every bit. A rounded integer is observed via the
source's signed IEEE class and its mathematical truncation. -/
def FloatRep (fmt : BinaryFloatFormat) (v : FloatObservation) (bits : BitVec fmt.width) : Prop :=
  match v with
  | .bitPattern z => z = bits.toNat
  | .roundedValue z s => observationClass fmt (.roundedValue z s) = decodeBits fmt bits.toNat ∧
      truncateClass (decodeBits fmt bits.toNat) = some z

theorem FloatRep.decoded {v : FloatObservation} {bits : BitVec fmt.width}
    (h : FloatRep fmt v bits) : observationClass fmt v = decodeBits fmt bits.toNat := by
  cases v with
  | bitPattern z => exact congrArg (decodeBits fmt) h
  | roundedValue => exact h.1

theorem FloatRep.neg {v : FloatObservation} {bits : BitVec fmt.width}
    (h : FloatRep fmt v bits) : FloatRep fmt (negFloat fmt v) (flipSign fmt bits) := by
  change encodeClass fmt (negClass (observationClass fmt v)) = _
  rw [h.decoded, float_neg_bits]

theorem FloatRep.unique {v : FloatObservation} {x y : BitVec fmt.width}
    (hx : FloatRep fmt v x) (hy : FloatRep fmt v y) : x = y := by
  have eq : (flipSign fmt x).toNat = (flipSign fmt y).toNat := by
    apply Int.ofNat_inj.mp
    rw [← float_neg_bits, ← float_neg_bits, ← hx.decoded, ← hy.decoded]
  exact (BitVec.xor_left_inj _).mp (BitVec.eq_of_toNat_eq eq)

variable {Γ : Type u} [CContext Γ] {Input : Type v}
  {bindings : Input → IntegerBindings} {value : Input → FloatObservation}

open LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Common.Memory (mem)

/-- A scalar operation works in every state satisfying its operands'
entry condition. One bit pattern must work across all such states. -/
def ScalarRunIn (entry : genv → env → temp_env → mem → Prop) (code : expr) :
    ScalarDecl → ScalarObservation → Prop
  | .integer k, .integerResult z => InRange k.kind z ∧
      ∀ {ge e le m}, entry ge e le m → ExactValue ge e le m code (intValue k.kind z)
  | .floating f, .floatResult x => ∃ bits, FloatRep f x bits ∧
      ∀ {ge e le m}, entry ge e le m → ExactValue ge e le m code (floatValue f bits)
  | _, _ => False

abbrev ScalarRun (lookup : IntegerBindings) :=
  ScalarRunIn (fun _ _ le _ => IntegerMatches lookup le)

/-- These nodes also accept operands compiled separately. Their laws
below require the operand type and value under the same entry condition. -/
def floatNegCode (fmt : BinaryFloatFormat) (x : expr) := expr.Eunop .Oneg x (floatType fmt)
def floatNotCode (x : expr) := expr.Eunop .Onotbool x (intType .s32)
def floatCastCode (fmt : BinaryFloatFormat) (x : expr) := expr.Ecast x (floatType fmt)
def intCastCode (k : IntKind) (x : expr) := expr.Ecast x (intType k)

theorem ScalarRunIn.neg {P x v} (ty : typeof x = floatType fmt)
    (arg : ScalarRunIn P x (.floating fmt) (.floatResult v)) :
    ScalarRunIn P (floatNegCode fmt x) (.floating fmt) (.floatResult (negFloat fmt v)) := by
  obtain ⟨bits, rep, run⟩ := arg
  refine ⟨_, rep.neg, ?_⟩
  intro ge e le m init
  apply unary_exact _ (run init)
  rw [ty]
  cases fmt <;> rfl

/-- A certificate for the existing checked scalar term. The same Clight
expression works on every input, including for computed operands. -/
structure FloatCode (a : CheckedScalarExpr Γ bindings (.floating fmt) value) where
  code : expr
  type_correct : typeof code = floatType fmt
  evaluate : ∀ i, ScalarRun (bindings i) code (.floating fmt) (.floatResult (value i))

def FloatCode.literal (Γ : Type u) [CContext Γ] (bindings : Input → IntegerBindings)
    (a : FloatLiteral fmt) :
    FloatCode (a.checked (Γ := Γ) (env := bindings)).scalar := by
  refine ⟨floatConstant fmt a.bits, ?_, fun _ => ⟨a.bits, rfl, ?_⟩⟩
  · cases fmt <;> rfl
  · intro ge e le m _
    exact float_constant_exact fmt a.bits ge e le m

def FloatCode.neg {a : CheckedScalarExpr Γ bindings (.floating fmt) value}
    (compiled : FloatCode a) : FloatCode a.floatNeg :=
  ⟨floatNegCode fmt compiled.code,rfl,fun i => ScalarRunIn.neg compiled.type_correct (compiled.evaluate i)⟩

/-- The exact evaluation theorem also identifies the source expression
whose checked derivation supplies the value on this input. -/
theorem FloatCode.correct {a : CheckedScalarExpr Γ bindings (.floating fmt) value}
    (compiled : FloatCode a) (i : Input) {le} (init : IntegerMatches (bindings i) le) ge e m :
    a.term.Evaluates .x86_64 (bindings i) (.floatResult (value i)) ∧
    typeof compiled.code = floatType fmt ∧
    ∀ v, eval_expr ge e le m compiled.code v ↔
      ∃ bits, FloatRep fmt (value i) bits ∧ observeFloat fmt v = some bits := by
  obtain ⟨bits, source, operand⟩ := compiled.evaluate i
  refine ⟨a.evaluates i, compiled.type_correct, fun v => ?_⟩
  rw [operand init v]
  constructor
  · intro eq
    exact ⟨bits, source, observe_float.mpr eq⟩
  · rintro ⟨bits', h, eq⟩
    rw [source.unique h]
    exact observe_float.mp eq

open CompCert4Lean.Flocq.IEEE754
open CompCert4Lean.Lib
open LeanC.Clight.IntegerModel

/-- Expose the port's comparison on the full fields from the bit decoder. -/
def fullCompare (fmt : BinaryFloatFormat) (x y : Binary.full_float) :
    Option CompCert4Lean.Foundation.Numbers.Rocq.Coq.comparison :=
  match Bcompare (prec := Bits.prec (mantissaWidth fmt)) (emax := Bits.emax (exponentWidth fmt))
      (FF2B_unchecked x) (FF2B_unchecked y) with
  | none => none
  | some .Lt => some .Lt
  | some .Eq => some .Eq
  | some .Gt => some .Gt

private theorem compare_zero (fmt : BinaryFloatFormat) (x : Binary.full_float) :
    Floats.cmp_of_comparison .Ceq (fullCompare fmt x (.F754_zero false)) =
      classIsZero (fullClass x) := by
  cases x with
  | F754_finite s _ _ | F754_infinity s => cases s <;> rfl
  | _ => rfl

theorem float_truth {v : FloatObservation} {bits : BitVec fmt.width} (h : FloatRep fmt v bits)
    (m : CompCert4Lean.Common.Memory.mem) :
    Cop.bool_val (floatValue fmt bits) (floatType fmt) m =
      some (!(classIsZero (observationClass fmt v))) := by
  rw [h.decoded, ← decoded_class, ← compare_zero fmt]
  cases fmt <;> rfl

/-- The integer result of a checked scalar expression can also be consumed
by operators that require an initialized integer value. -/
structure ScalarIntegerCode {d : IntegerDecl} {f : Input → Int}
    (a : CheckedScalarExpr Γ bindings (.integer d) f) where
  code : expr
  type_correct : typeof code = intType d.kind
  evaluate : ∀ i, ScalarRun (bindings i) code (.integer d) (.integerResult (f i))

theorem ScalarIntegerCode.correct {d : IntegerDecl} {f : Input → Int}
    {a : CheckedScalarExpr Γ bindings (.integer d) f}
    (compiled : ScalarIntegerCode a) (i : Input) {le} (init : IntegerMatches (bindings i) le) ge e m :
    a.term.Evaluates .x86_64 (bindings i) (.integerResult (f i)) ∧
    typeof compiled.code = intType d.kind ∧ InRange d.kind (f i) ∧
    observeInt d.kind (intValue d.kind (f i)) = some (f i) ∧
    ExactValue ge e le m compiled.code (intValue d.kind (f i)) :=
  ⟨a.evaluates i, compiled.type_correct, (compiled.evaluate i).1,
    observe_int (compiled.evaluate i).1, (compiled.evaluate i).2 init⟩

def ScalarIntegerCode.ofInteger {d : IntegerDecl} {f : Input → Int}
    (a : CheckedInteger Γ bindings d f) : ScalarIntegerCode a.scalar := by
  have compiled := integer_lowering a
  refine ⟨lowerInteger a.term.tree, compiled.type_correct, fun i => ?_⟩
  obtain ⟨range, _, evaluated⟩ := compiled.evaluate i
  exact ⟨range,fun init => evaluated init _ _ _⟩

theorem ScalarRunIn.logicalNot {P x v} (ty : typeof x = floatType fmt)
    (arg : ScalarRunIn P x (.floating fmt) (.floatResult v)) :
    ScalarRunIn P (floatNotCode x) (.integer (.fixed .s32)) (.integerResult (notFloat fmt v)) := by
  obtain ⟨_, rep, run⟩ := arg
  constructor
  · change InRange .s32 (truthInt _)
    unfold truthInt
    split <;> decide
  intro ge e le m init
  apply unary_exact _ (run init)
  rw [ty]
  change Cop.sem_notbool _ _ _ = some (intValue .s32 (notFloat fmt v))
  rw [Cop.sem_notbool, float_truth rep, notFloat]
  cases classIsZero (observationClass fmt v) <;> rfl

def FloatCode.logicalNot {a : CheckedScalarExpr Γ bindings (.floating fmt) value}
    (compiled : FloatCode a) : ScalarIntegerCode a.floatNot :=
  ⟨floatNotCode compiled.code,rfl,fun i => ScalarRunIn.logicalNot compiled.type_correct (compiled.evaluate i)⟩

end LeanC.Native
