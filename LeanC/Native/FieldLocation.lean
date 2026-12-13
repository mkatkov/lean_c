import LeanC.Native.FieldBounds
import LeanC.Native.LocalAddress

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {ge : genv} {e : env} {le : temp_env} {m : mem} {a : expr}
    {b : block} {ofs : ptrofs}

/-- Only lvalues can designate a struct or union in a field selection.
The By_copy rule returns the base pointer without reading any bytes. -/
theorem base_pointer (location : ExactLocation ge e le m a b ofs .Full)
    (mode : access_mode (typeof a) = .By_copy) :
    ExactValue ge e le m a (.Vptr b ofs) := by
  have loc := (location _ _ _).mpr ⟨rfl,rfl,rfl⟩
  intro v
  constructor
  · intro evaluated
    cases loc <;> cases evaluated with
    | eval_Elvalue _ _ _ _ _ place read =>
      obtain ⟨rfl, rfl, rfl⟩ := (location _ _ _).mp place
      cases read with
      | deref_loc_value _ _ h _ => cases (mode.symm.trans h)
      | deref_loc_reference | deref_loc_copy => rfl
  · rintro rfl
    exact .eval_Elvalue _ _ _ _ _ loc (.deref_loc_copy mode)

variable {u v : Bool} {tag : Nat} {co : composite} {id : ident} {off : Z} {bf : bitfield}

theorem field_location (base : ExactLocation ge e le m a b ofs .Full)
    (ty : typeof a = schemaType u tag v) (found : PTree.get (tempId tag) ge.genv_cenv = some co)
    (layout : offsetFrom ge.genv_cenv u .Z0 id co.co_members = .OK (off,bf))
    (result : Ctypes.type) :
    ExactLocation ge e le m (.Efield a id result) b (Ptrofs.add ofs (Ptrofs.repr off)) bf := by
  have ptr := base_pointer base (by rw [ty]; cases u <;> rfl)
  intro loc delta slice
  constructor
  · intro run
    cases run with
    | eval_Efield_struct _ _ _ _ _ _ _ _ _ _ ha ht reg offset =>
      cases u with
      | true => cases ty.symm.trans ht
      | false =>
        cases ty.symm.trans ht
        cases Option.some.inj (reg.symm.trans found)
        cases (ptr _).mp ha
        cases offset.symm.trans layout
        exact ⟨rfl, rfl, rfl⟩
    | eval_Efield_union _ _ _ _ _ _ _ _ _ _ ha ht reg offset =>
      cases u with
      | false => cases ty.symm.trans ht
      | true =>
        cases ty.symm.trans ht
        cases Option.some.inj (reg.symm.trans found)
        cases (ptr _).mp ha
        cases offset.symm.trans layout
        exact ⟨rfl, rfl, rfl⟩
  · rintro ⟨rfl, rfl, rfl⟩
    have ha := (ptr _).mpr rfl
    cases u with
    | false => exact .eval_Efield_struct _ _ _ _ _ _ _ _ _ _ ha ty found layout
    | true => exact .eval_Efield_union _ _ _ _ _ _ _ _ _ _ ha ty found layout

/-- Compute byte and bit coordinates from the actual Clight field nodes
and the registered layout. No memory state or execution is required. -/
def coordinates (ce : composite_env) : expr → Option (Int × bitfield)
  | .Evar .. | .Ederef (.Evar ..) _ => some (0, .Full)
  | .Efield a id _ => do
    let (x, .Full) ← coordinates ce a | none
    let (u, tag) ← match typeof a with
      | .Tstruct tag _ => some (false, tag)
      | .Tunion tag _ => some (true, tag)
      | _ => none
    let co ← PTree.get tag ce
    match offsetFrom ce u .Z0 id co.co_members with
    | .OK (y, bf) => some (x + intOfZ y, bf)
    | .Error _ => none
  | _ => none

theorem coordinates_field {ce : composite_env} {x : Int}
    (prior : coordinates ce a = some (x,.Full)) (ty : typeof a = schemaType u tag v)
    (found : PTree.get (tempId tag) ce = some co)
    (layout : offsetFrom ce u .Z0 id co.co_members = .OK (off,bf)) (result : Ctypes.type) :
    coordinates ce (.Efield a id result) = some (x + intOfZ off, bf) := by
  cases u <;> simp [coordinates, prior, ty, schemaType, found, layout]

def fieldCode (a : expr) (v : Bool) (i : Nat) (d : CheckedMember) : expr :=
  .Efield a (tempId i) (selectedType v d.val)

variable {rows : List Row} {r : Row} {i : Nat} {d : CheckedMember}

/-- A single field step, including inherited qualification, padding
exclusion, a computed byte offset and the exact Clight lvalue. -/
theorem Built.field (built : Built rows ge.genv_cenv) (declared : r ∈ rows)
    (present : r.2.2[i]? = some d) (selectable : padding d.val = false)
    (ty : typeof a = schemaType r.2.1 r.1 v) :
    typeof (fieldCode a v i d) = memberResult v (lowerMember i d) ∧
    ∃ off bf, Slice d.val bf ∧ SliceFits bf ∧
      Within ge.genv_cenv (typeof a) (typeof (fieldCode a v i d)) (intOfZ off) ∧
      (∀ {x}, coordinates ge.genv_cenv a = some (x,.Full) →
        coordinates ge.genv_cenv (fieldCode a v i d) = some (x + intOfZ off, bf)) ∧
      ∀ {e le m b ofs},
        ExactLocation ge e le m a b ofs .Full →
        ExactLocation ge e le m (fieldCode a v i d) b (Ptrofs.add ofs (Ptrofs.repr off)) bf := by
  obtain ⟨co, off, bf, found, layout, shape⟩ := built.offset declared present selectable
  obtain ⟨within, fits⟩ := built.bounds declared present selectable found layout v
  refine ⟨(member_result _ _ _).symm, off, bf, shape, fits, ?_,
    fun prior => coordinates_field prior ty found layout _, fun base => field_location base ty found layout _⟩
  rw [ty]
  exact within

/-- Addition of Clight pointer offsets is addition of byte offsets modulo
the pointer width. Range checks are needed only to recover unsigned bytes. -/
theorem add_offset (x : Int) (y : Z) :
    Ptrofs.add (Ptrofs.repr (zOfInt x)) (Ptrofs.repr y) = Ptrofs.repr (zOfInt (x + intOfZ y)) := by
  have sum : zOfInt (x + intOfZ y) = ZArith.BinInt.Z.add (zOfInt x) y := by
    unfold ZArith.BinInt.Z.add
    rw [intOfZ_zOfInt]
  rw [sum]
  exact (Int64.eqm_samerepr_proof _ _ (Int64.eqm_add_proof _ _ _ _
    (Int64.eqm_unsigned_repr_proof (zOfInt x)) (Int64.eqm_unsigned_repr_proof y))).symm

end LeanC.Native.Aggregate
