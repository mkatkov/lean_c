import LeanC.Native.FloatUnary

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.FloatModel LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Cfrontend
open CompCert4Lean.Lib
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq.IEEE754
open CompCert4Lean.Flocq.Core.Zaux (cond_Zopp)
attribute [local instance] Binary.binary64_normalize_certificate_proof Binary.binary32_normalize_certificate_proof

private theorem scale_z (e : positive) :
    IEEE754_extra.Zpower_pos Bits.Ztwo e = zOfInt (shiftScale (posToNat e)) := by
  change zOfInt ((2 : Int) ^ posToNat e) = zOfInt ((↑((2 : Nat) ^ posToNat e)) : Int)
  rw [Int.natCast_pow]
  rfl

private theorem div_scale (m : Z) (e : positive) :
    Bits.Zdiv m (IEEE754_extra.Zpower_pos Bits.Ztwo e) =
      zOfInt ((intOfZ m).fdiv (shiftScale (posToNat e))) := by
  rw [scale_z]
  let d := shiftScale (posToNat e)
  have pos : 0 < d := scale_pos _
  change zOfInt (if intOfZ (zOfInt d) = 0 then 0
    else if 0 < intOfZ (zOfInt d) then intOfZ m / intOfZ (zOfInt d)
    else _) = zOfInt ((intOfZ m).fdiv d)
  rw [intOfZ_zOfInt, ite_eq_right (Int.ne_of_gt pos), ite_eq_left pos,
    Int.fdiv_eq_ediv_of_nonneg _ (Int.le_of_lt pos)]

private theorem signed_z (s : Bool) (m : Z) :
    cond_Zopp s m = zOfInt (signMagnitude s (intOfZ m)) := by
  cases s
  · exact (zOfInt_intOfZ m).symm
  · rfl

private theorem truncate_full (prec emax : Z) (x : Binary.full_float) :
    IEEE754_extra.ZofB (Binary.FF2B_unchecked (prec := prec) (emax := emax) x) =
      (truncateClass (fullClass x)).map zOfInt := by
  cases x with
  | F754_finite s m e =>
    cases e with
    | Z0 =>
      change some (cond_Zopp s (Zpos m)) =
        some (zOfInt (signMagnitude s ((posToNat m : Int) * 1)))
      rw [signed_z, Int.mul_one]
      rfl
    | Zpos e =>
      have pos := Int.natCast_pos.mpr (posToNat_positive e)
      have trunc : truncatedMagnitude (posToNat m) (posToNat e) =
          (posToNat m : Int) * shiftScale (posToNat e) := by
        unfold truncatedMagnitude
        exact ite_eq_right (fun h => (by omega : ¬ (posToNat e : Int) < 0) (of_decide_eq_true h))
      change some (Bits.Zmul (cond_Zopp s (Zpos m)) (IEEE754_extra.Zpower_pos Bits.Ztwo e)) =
        some (zOfInt (signMagnitude s (truncatedMagnitude (posToNat m) (posToNat e))))
      rw [signed_z, scale_z, trunc]
      change some (zOfInt (intOfZ (zOfInt _) * intOfZ (zOfInt _))) = _
      rw [intOfZ_zOfInt, intOfZ_zOfInt]
      cases s
      · rfl
      · exact congrArg (fun z => some (zOfInt z)) (Int.neg_mul _ _)
    | Zneg e =>
      have pos := Int.natCast_pos.mpr (posToNat_positive e)
      have trunc : truncatedMagnitude (posToNat m) (-(posToNat e : Int)) =
          (posToNat m : Int).fdiv (shiftScale (posToNat e)) := by
        unfold truncatedMagnitude
        rw [ite_eq_left (decide_eq_true (show -(posToNat e : Int) < 0 by omega))]
        change (posToNat m : Int).fdiv (shiftScale (- -(posToNat e : Int))) = _
        rw [Int.neg_neg]
      change some (cond_Zopp s (Bits.Zdiv (Zpos m) (IEEE754_extra.Zpower_pos Bits.Ztwo e))) =
        some (zOfInt (signMagnitude s (truncatedMagnitude (posToNat m) (-(posToNat e : Int)))))
      rw [signed_z, div_scale, intOfZ_zOfInt, trunc]
      rfl
  | _ => rfl

variable {fmt : BinaryFloatFormat} {v : FloatObservation} {bits : BitVec fmt.width}

theorem FloatRep.truncated (h : FloatRep fmt v bits) :
    truncateClass (fullClass (decodedFloat fmt bits.toNat)) = truncateFloat fmt v := by
  rw [decoded_class]
  cases v with
  | bitPattern z =>
    change z = bits.toNat at h
    subst z
    rfl
  | roundedValue => exact h.2

private def register (fmt : BinaryFloatFormat) (bits : BitVec fmt.width) (k : IntKind) :=
  let reg := castRegister k
  IEEE754_extra.ZofB_range (Binary.FF2B_unchecked
    (prec := Bits.prec (mantissaWidth fmt)) (emax := Bits.emax (exponentWidth fmt))
    (decodedFloat fmt bits.toNat)) (zOfInt (lowerBound reg)) (zOfInt (lowerBound reg + span reg - 1))

private theorem register_correct (k : IntKind) (h : FloatRep fmt v bits) :
    register fmt bits k = ((truncateFloat fmt v).bind (checkInt (castRegister k))).map zOfInt := by
  unfold register
  dsimp only
  rw [IEEE754_extra.ZofB_range, truncate_full, h.truncated]
  cases truncateFloat fmt v with
  | none => rfl
  | some z =>
    let reg := castRegister k
    let lo := lowerBound reg
    let hi := lo + span reg - 1
    change (if ((if intOfZ (zOfInt lo) ≤ intOfZ (zOfInt z) then true else false) &&
      (if intOfZ (zOfInt z) ≤ intOfZ (zOfInt hi) then true else false)) then some (zOfInt z)
      else none) = (checkInt reg z).map zOfInt
    rw [intOfZ_zOfInt, intOfZ_zOfInt, intOfZ_zOfInt]
    by_cases fit : InRange reg z
    · rw [checkInt_some.mpr ⟨rfl, fit⟩, ite_eq_left fit.1,
        ite_eq_left (show z ≤ hi from Int.le_sub_one_iff.mpr fit.2)]
      rfl
    · have out : checkInt reg z = none := by
        cases eq : checkInt reg z with
        | none => rfl
        | some _ => exact (fit (checkInt_some.mp eq).2).elim
      rw [out]
      unfold hi lo
      unfold InRange at fit
      split <;> split <;> first | rfl | omega

private theorem float_cast_register (fmt : BinaryFloatFormat) (bits : BitVec fmt.width)
    (k : IntKind) (m : CompCert4Lean.Common.Memory.mem) :
    Cop.sem_cast (floatValue fmt bits) (floatType fmt) (intType k) m =
      (register fmt bits k).map (fun z => resize k (Integers.Int.repr z) (Integers.Int64.repr z)) := by
  have eq : Cop.sem_cast (floatValue fmt bits) (floatType fmt) (intType k) m =
      match k with
      | .s64 | .u64 => ((register fmt bits k).map Integers.Int64.repr).map .Vlong
      | _ => ((register fmt bits k).map Integers.Int.repr).map (fun i => resize k i (longWord 0)) := by
    cases fmt <;> cases k <;> rfl
  rw [eq]
  cases k <;> simp only [Option.map_map] <;> rfl

/-- Definedness in both directions. The target truncates toward zero,
checks the signed or unsigned register range and only then narrows. -/
theorem float_to_int (k : IntKind) (h : FloatRep fmt v bits)
    (m : CompCert4Lean.Common.Memory.mem) :
    Cop.sem_cast (floatValue fmt bits) (floatType fmt) (intType k) m =
      (floatToInt fmt k v).map (intValue k) := by
  rw [float_cast_register, register_correct k h, floatToInt]
  cases truncateFloat fmt v with
  | none => rfl
  | some z =>
    simp only [Model.bind1, narrowTruncated, Option.bind_some]
    cases checkInt (castRegister k) z with
    | none => rfl
    | some n => exact congrArg some (resized k n)

variable {Γ : Type u} [CContext Γ] {Input : Type v}
  {bindings : Input → IntegerBindings} {value : Input → FloatObservation}
  {a : CheckedScalarExpr Γ bindings (.floating fmt) value}

/-- An invalid conversion has no Clight derivation. This direction also
covers a raw attempted cast before the checked constructor can be called. -/
theorem FloatCode.cast_evaluation (k : IntKind) (compiled : FloatCode a)
    (i : Input) {le} (init : IntegerMatches (bindings i) le) ge e m result :
    eval_expr ge e le m (intCastCode k compiled.code) result ↔
      ∃ z, floatToInt fmt k (value i) = some z ∧ result = intValue k z := by
  obtain ⟨payload, source, operand⟩ := compiled.evaluate i
  have exactArg := operand (ge := ge) (e := e) (m := m) init
  constructor
  · intro ev
    cases ev with
    | cast _ _ _ _ arg cast =>
      rw [(exactArg _).mp arg, compiled.type_correct, float_to_int k source] at cast
      obtain ⟨z, eq, out⟩ := Option.map_eq_some_iff.mp cast
      exact ⟨z, eq, out.symm⟩
    | eval_Elvalue _ _ _ _ _ loc _ => cases loc
  · rintro ⟨z, eq, rfl⟩
    apply (cast_exact _ exactArg _ _).mpr rfl
    rw [compiled.type_correct, float_to_int k source, eq]
    rfl

theorem ScalarRunIn.toInteger {P x v z} (k : IntKind) (ty : typeof x = floatType fmt)
    (arg : ScalarRunIn P x (.floating fmt) (.floatResult v))
    (defined : floatToInt fmt k v = some z) :
    ScalarRunIn P (intCastCode k x) (.integer (.fixed k)) (.integerResult z) := by
  obtain ⟨_, rep, run⟩ := arg
  constructor
  · obtain ⟨_,_,_,eq⟩ := floatToInt_some.mp defined
    rw [← eq]
    exact convert_range _ _
  intro ge e le m init
  apply cast_exact _ (run init)
  rw [ty,float_to_int k rep,defined]
  rfl

/-- Compile the original scalar conversion and its existing domain proof. -/
def FloatCode.toInteger (k : IntKind) (compiled : FloatCode a)
    (defined : ∀ i, (floatToInt fmt k (value i)).isSome) :
    ScalarIntegerCode (a.toInteger k defined) :=
  ⟨intCastCode k compiled.code,rfl,fun i =>
    ScalarRunIn.toInteger k compiled.type_correct (compiled.evaluate i) (Option.some_get (defined i)).symm⟩

/-- The stronger source premises determine the value of the ordinary cast.
Reuse its code and evaluation proof for the exact result. -/
def FloatCode.toIntegerExact (k : IntKind) (compiled : FloatCode a) (result : Input → Int)
    (truncated : ∀ i, truncateFloat fmt (value i) = some (result i))
    (fits : ∀ i, InRange k (result i)) :
    ScalarIntegerCode (a.toIntegerExact k result truncated fits) := by
  have exactValue := fun i => floatToInt_exact (truncated i) (fits i)
  have ok := fun i => Option.isSome_of_eq_some (exactValue i)
  let cast := compiled.toInteger k ok
  refine ⟨cast.code,cast.type_correct,fun i => ?_⟩
  have run := cast.evaluate i
  rw [Option.get_of_eq_some (ok i) (exactValue i)] at run
  exact run

end LeanC.Native
