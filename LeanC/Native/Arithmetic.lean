import LeanC.Clight.Scalar
import CompCert4Lean.Cfrontend.Clight

/-! The scalar source model uses Lean integers. This module relates them to the
actual CompCert4Lean machine words and operations on the selected target. -/
namespace LeanC.Native
open LeanC.Clight.Model
open CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Values (val)
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (intOfZ zOfInt intOfZ_zOfInt)
open CompCert4Lean.Lib
open CompCert4Lean.Lib.Integers.Int
  (repr signed unsigned eqm_samerepr_proof eqm_unsigned_repr_proof)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def word (x : Int) := repr (zOfInt x)
def represent (x : Int) : val := .Vint (word x)
abbrev Fits (x : Int) : Prop := -2147483648 ≤ x ∧ x ≤ 2147483647

theorem signed_word {x : Int} (h : Fits x) : signed (word x) = zOfInt x := by
  apply Integers.Int.signed_repr_proof
  change -2147483648 ≤ intOfZ (zOfInt x) ∧ intOfZ (zOfInt x) ≤ 2147483647
  rw [intOfZ_zOfInt]
  exact h

theorem observe_word {x : Int} (h : Fits x) : intOfZ (signed (word x)) = x := by
  rw [signed_word h, intOfZ_zOfInt]

private theorem word_neg (x : Int) : Integers.Int.neg (word x) = word (-x) := by
  have eq := eqm_samerepr_proof _ _ (Zbits.eqmod_neg _ _ _ (eqm_unsigned_repr_proof (zOfInt x)))
  change repr (zOfInt (-intOfZ (zOfInt x))) = Integers.Int.neg (word x) at eq
  rw [intOfZ_zOfInt] at eq
  exact eq.symm

private theorem word_add (x y : Int) : Integers.Int.add (word x) (word y) = word (x + y) := by
  have eq := eqm_samerepr_proof _ _ (Integers.Int.eqm_add_proof _ _ _ _
    (eqm_unsigned_repr_proof (zOfInt x)) (eqm_unsigned_repr_proof (zOfInt y)))
  change repr (zOfInt (intOfZ (zOfInt x) + intOfZ (zOfInt y))) =
    Integers.Int.add (word x) (word y) at eq
  rw [intOfZ_zOfInt, intOfZ_zOfInt] at eq
  exact eq.symm

private theorem word_sub (x y : Int) : Integers.Int.sub (word x) (word y) = word (x - y) := by
  rw [Integers.Int.sub_add_opp_proof, word_neg, word_add, Int.sub_eq_add_neg]

private theorem word_mul (x y : Int) : Integers.Int.mul (word x) (word y) = word (x * y) := by
  have eq := eqm_samerepr_proof _ _ (Zbits.eqmod_mult _ _ _ _ _
    (eqm_unsigned_repr_proof (zOfInt x)) (eqm_unsigned_repr_proof (zOfInt y)))
  change repr (zOfInt (intOfZ (zOfInt x) * intOfZ (zOfInt y))) =
    Integers.Int.mul (word x) (word y) at eq
  rw [intOfZ_zOfInt, intOfZ_zOfInt] at eq
  exact eq.symm

private theorem word_div {x y : Int} (hx : Fits x) (hy : Fits y) :
    Integers.Int.divs (word x) (word y) = word (x.tdiv y) := by
  change repr (zOfInt ((intOfZ (signed (word x))).tdiv (intOfZ (signed (word y))))) = _
  rw [observe_word hx, observe_word hy]
  rfl

private theorem word_rem {x y : Int} (hx : Fits x) (hy : Fits y) :
    Integers.Int.mods (word x) (word y) = word (x.tmod y) := by
  let a := intOfZ (signed (word x))
  let b := intOfZ (signed (word y))
  change repr (zOfInt (a - intOfZ (zOfInt (intOfZ (zOfInt (a.tdiv b)) * b)))) = _
  dsimp only [a, b]
  rw [observe_word hx, observe_word hy, intOfZ_zOfInt, intOfZ_zOfInt, Int.tmod_def, Int.mul_comm y]
  rfl

theorem neq_word {x y : Int} (hx : Fits x) (hy : Fits y) (ne : x ≠ y) :
    Integers.Int.eq (word x) (word y) = false := by
  apply Integers.Int.eq_false_proof
  intro eq
  apply ne
  exact (observe_word hx).symm.trans ((congrArg (fun w => intOfZ (signed w)) eq).trans (observe_word hy))

private def divisionFault (x y : Int) :=
  Integers.Int.eq (word y) Integers.Int.zero ||
    (Integers.Int.eq (word x) (repr Integers.Int.min_signed) && Integers.Int.eq (word y) Integers.Int.mone)

private theorem division_safe {x y : Int} (hx : Fits x) (hy : Fits y)
    (domain : I32DivisionDefined x y) : divisionFault x y = false := by
  change (Integers.Int.eq (word y) (word 0) ||
    (Integers.Int.eq (word x) (word (-2147483648)) && Integers.Int.eq (word y) (word (-1)))) = false
  rw [neq_word hy (by decide) domain.1]
  by_cases least : x = -2147483648
  · have safe : y ≠ -1 := by
      intro bad
      subst x y
      exact absurd domain.2 (by decide)
    rw [neq_word hy (by decide) safe, Bool.and_false]
    rfl
  · rw [neq_word hx (by decide) least]
    rfl

theorem narrow_word (x : Int) : Integers.Int.zero_ext (zOfInt 8) (word x) = word (x % 256) := by
  rw [← Integers.Int.repr_unsigned_proof (Integers.Int.zero_ext _ _),
    Integers.Int.zero_ext_mod_proof_api _ _ (by change (0 : Int) ≤ 8 ∧ (8 : Int) < 32; decide)]
  unfold word
  rw [Integers.Int.unsigned_repr_eq_proof]
  change repr (zOfInt (intOfZ (zOfInt (intOfZ (zOfInt x) % 4294967296)) % 256)) = _
  rw [intOfZ_zOfInt, intOfZ_zOfInt, Int.emod_emod_of_dvd _ (by decide : (256 : Int) ∣ 4294967296)]

def scalarType : Kind → Ctypes.type
  | .signedInt => Ctypes.type_int32s
  | .unsignedByte => .Tint .I8 .Unsigned Ctypes.noattr

def targetOp (op : Op) : Cop.binary_operation := chooseOp op .Oadd .Osub .Omul .Odiv .Omod

theorem checked_result {x z : Int} (h : checked x = some z) : x = z ∧ Fits x := by
  rw [checked_eq] at h
  unfold checkedI32 at h
  split at h
  · exact ⟨Option.some.inj h, of_decide_eq_true ‹intFits .I32 true x = true›⟩
  · contradiction

private theorem division_result {x y answer z : Int} (h : division x y answer = some z) :
    answer = z ∧ Fits answer ∧ I32DivisionDefined x y := by
  rw [division_eq] at h
  split at h
  · contradiction
  · rename_i nz
    obtain ⟨q, ok, res⟩ := Option.bind_eq_some_iff.mp h
    rw [← checked_eq] at ok res
    exact ⟨(checked_result res).1, (checked_result res).2, nz, decide_eq_true (checked_result ok).2⟩

theorem unary_correct (k : Kind) (x : Int) (m : mem) :
    Cop.sem_unary_operation .Oneg (represent x) (scalarType k) m = some (represent (-x)) := by
  cases k <;> change some (val.Vint (Integers.Int.neg (word x))) = _ <;> rw [word_neg] <;> rfl

theorem cast_correct (src dst : Kind) (x : Int) (m : mem) :
    Cop.sem_cast (represent x) (scalarType src) (scalarType dst) m =
      some (represent (match dst with | .signedInt => x | .unsignedByte => x % 256)) := by
  cases src <;> cases dst <;> try rfl
  all_goals
    change some (val.Vint (Integers.Int.zero_ext (zOfInt 8) (word x))) = _
    rw [narrow_word]
    rfl

theorem binary_correct (ce : Ctypes.composite_env) (m : mem) (op : Op)
    (left right : Kind) {x y z : Int} (hx : Fits x) (hy : Fits y) (result : applyOp op x y = some z) :
    Fits z ∧ Cop.sem_binary_operation ce (targetOp op)
      (represent x) (scalarType left) (represent y) (scalarType right) m = some (represent z) := by
  have promote : Cop.sem_binary_operation ce (targetOp op)
      (represent x) (scalarType left) (represent y) (scalarType right) m =
      Cop.sem_binary_operation ce (targetOp op)
      (represent x) Ctypes.type_int32s (represent y) Ctypes.type_int32s m := by
    cases op <;> cases left <;> cases right <;> rfl
  rw [promote]
  cases op with
  | plusOp =>
    obtain ⟨rfl, fits⟩ := checked_result (x := x + y) result
    refine ⟨fits, ?_⟩
    change some (val.Vint (Integers.Int.add (word x) (word y))) = _
    rw [word_add]
    rfl
  | minusOp =>
    obtain ⟨rfl, fits⟩ := checked_result (x := x - y) result
    refine ⟨fits, ?_⟩
    change some (val.Vint (Integers.Int.sub (word x) (word y))) = _
    rw [word_sub]
    rfl
  | timesOp =>
    obtain ⟨rfl, fits⟩ := checked_result (x := x * y) result
    refine ⟨fits, ?_⟩
    change some (val.Vint (Integers.Int.mul (word x) (word y))) = _
    rw [word_mul]
    rfl
  | quotOp =>
    obtain ⟨rfl, fits, domain⟩ := division_result (x := x) (y := y) (answer := x.tdiv y) result
    refine ⟨fits, ?_⟩
    change (if divisionFault x y then none else some (val.Vint (Integers.Int.divs (word x) (word y)))) = _
    rw [division_safe hx hy domain, word_div hx hy]
    rfl
  | remOp =>
    obtain ⟨rfl, fits, domain⟩ := division_result (x := x) (y := y) (answer := x.tmod y) result
    refine ⟨fits, ?_⟩
    change (if divisionFault x y then none else some (val.Vint (Integers.Int.mods (word x) (word y)))) = _
    rw [division_safe hx hy domain, word_rem hx hy]
    rfl

end LeanC.Native
