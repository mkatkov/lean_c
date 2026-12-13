import LeanC.Native.StaticLifetime
import LeanC.Native.FieldEvaluation

namespace LeanC.Native.Static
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
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Memdata (size_chunk align_chunk)
open CompCert4Lean.Common.Memtype
open CompCert4Lean.Common.AST (init_data init_data_size init_data_list_size globvar memory_chunk prog_defmap)

variable {ge : genv} {e : env} {le : temp_env} {m : mem} {b : block} {ofs : ptrofs}
    {id : ident} {s : StaticLiteral} {ix : expr} {n : Nat}

theorem global_location (s : StaticLiteral) (sym : Genv.find_symbol ge.genv_genv id = some b)
    (fresh : PTree.get id e = none) : ExactLocation ge e le m (place id s) b Ptrofs.zero .Full :=
  exact_global _ sym fresh

theorem decay (s : StaticLiteral) (sym : Genv.find_symbol ge.genv_genv id = some b)
    (fresh : PTree.get id e = none) : ExactValue ge e le m (place id s) (.Vptr b Ptrofs.zero) :=
  Aggregate.read_exact (global_location s sym fresh) (.deref_loc_reference rfl)

def address (id : ident) (s : StaticLiteral) (ix : expr) : expr :=
  .Ebinop .Oadd (place id s) ix (.Tpointer (intType (literalKind s.form)) noattr)

def indexed (id : ident) (s : StaticLiteral) (ix : expr) : expr :=
  .Ederef (address id s ix) (intType (literalKind s.form))

def offset (s : StaticLiteral) (n : Nat) : Int := integerBytes (literalKind s.form) * (n : Int)

theorem extent (lit : CheckedStaticLiteral) :
    0 < lit.source.count ∧ offset lit.source lit.source.count ≤ 18446744073709551615 := by
  have fits := lit.fits
  change (decide (0 < (lit.source.values.length : Int)) &&
    decide (offset lit.source lit.source.values.length ≤ 18446744073709551615)) = true at fits
  rw [lit.source.values_length, Bool.and_eq_true, decide_eq_true_eq, decide_eq_true_eq] at fits
  exact ⟨by omega, fits.2⟩

theorem offset_mono (s : StaticLiteral) {i j : Nat} (le : i ≤ j) : offset s i ≤ offset s j := by
  have pos := (element_layout (PTree.empty _) (literalKind s.form) 0).positive
  exact Int.mul_le_mul_of_nonneg_left (Int.ofNat_le.mpr le) (Int.le_of_lt pos)

/-- The endpoint itself is representable. Dereferencing it requires a
strict bound and is ruled out separately below. -/
theorem representable (lit : CheckedStaticLiteral) (inside : n ≤ lit.source.count) :
    InRange .u64 n ∧ InRange .u64 (offset lit.source n) := by
  have hi := Int.le_trans (offset_mono lit.source inside) (extent lit).2
  have lo : (n : Int) ≤ offset lit.source n := by
    have pos := (element_layout (PTree.empty _) (literalKind lit.source.form) 0).positive
    have h := Int.mul_le_mul_of_nonneg_right (by omega : 1 ≤ integerBytes (literalKind lit.source.form))
      (Int.natCast_nonneg n)
    rw [Int.one_mul] at h
    exact h
  simp only [InRange, lowerBound, span]
  omega

theorem pointer_add (ce : composite_env) (m : mem) (s : StaticLiteral) (n : Nat) (b : block) :
    Cop.sem_binary_operation ce .Oadd (.Vptr b Ptrofs.zero) (global s).gvar_info
      (.Vlong (longWord n)) (intType .u64) m =
      some (.Vptr b (Ptrofs.repr (zOfInt (offset s n)))) := by
  let k := literalKind s.form
  change some (val.Vptr b (Ptrofs.add Ptrofs.zero (Ptrofs.mul (Ptrofs.repr (sizeof ce (intType k)))
    (Ptrofs.of_int64 (longWord n))))) = _
  have size : sizeof ce (intType k) = zOfInt (integerBytes k) := by
    rw [← (element_layout ce k 0).size, zOfInt_intOfZ]
  have cast : Ptrofs.of_int64 (longWord n) = longWord n := Int64.repr_unsigned_proof _
  rw [Ptrofs.add_zero_l_proof, size, cast]
  change some (val.Vptr b (CompCert4Lean.Lib.Integers.Int64.mul (longWord (integerBytes k)) (longWord n))) = _
  rw [long_mul]
  rfl

/-- Any U64 expression computing the index can be used in this Clight
address calculation, including the representable one-past address. -/
theorem address_exact (lit : CheckedStaticLiteral) (sym : Genv.find_symbol ge.genv_genv id = some b)
    (fresh : PTree.get id e = none) (ty : typeof ix = intType .u64)
    (eval : ExactValue ge e le m ix (.Vlong (longWord n))) (inside : n ≤ lit.source.count) :
    let ptr := Ptrofs.repr (zOfInt (offset lit.source n))
    Ptrofs.unsigned ptr = zOfInt (offset lit.source n) ∧
      ExactValue ge e le m (address id lit.source ix) (.Vptr b ptr) := by
  refine ⟨unsigned_long (representable lit inside).2,
    binary_exact _ (decay lit.source sym fresh) eval ?_⟩
  rw [ty]
  exact pointer_add _ _ _ _ _

theorem deref_exact {p : expr} (ty : Ctypes.type) (ptr : ExactValue ge e le m p (.Vptr b ofs)) :
    ExactLocation ge e le m (.Ederef p ty) b ofs .Full := by
  intro loc off bf
  constructor
  · intro run
    cases run with
    | eval_Ederef _ _ _ _ ha => cases (ptr _).mp ha; exact ⟨rfl,rfl,rfl⟩
  · rintro ⟨rfl,rfl,rfl⟩
    exact .eval_Ederef _ _ _ _ ((ptr _).mpr rfl)


/-- The current value at a checked position need not be the initializer. -/
theorem index_current (lit : CheckedStaticLiteral) {values : Fin lit.source.count → Int}
    (ready : Initialized ge id lit.source m b values) (fresh : PTree.get id e = none)
    (i : Fin lit.source.count) (ty : typeof ix = intType .u64)
    (eval : ExactValue ge e le m ix (.Vlong (longWord i.val))) :
    let addr := Ptrofs.repr (zOfInt (offset lit.source i.val))
    Ptrofs.unsigned addr = zOfInt (offset lit.source i.val) ∧
    ExactLocation ge e le m (indexed id lit.source ix) b addr .Full ∧
    ExactValue ge e le m (indexed id lit.source ix)
      (intValue (literalKind lit.source.form) (values i)) := by
  obtain ⟨unsigned,addr⟩ := address_exact lit ready.symbol fresh ty eval (Nat.le_of_lt i.isLt)
  refine ⟨unsigned,deref_exact _ addr,
    Aggregate.read_exact (deref_exact _ addr) (.deref_loc_value _ _
      (element_layout ge.genv_cenv (literalKind lit.source.form) (values i)).mode ?_)⟩
  rw [Mem.loadv,unsigned]
  exact ready.read i

theorem index_exact (lit : CheckedStaticLiteral) (ready : Initialized ge id lit.source m b)
    (fresh : PTree.get id e = none) (ty : typeof ix = intType .u64)
    (eval : ExactValue ge e le m ix (.Vlong (longWord n))) {z : Int}
    (atIndex : lit.source.values[n]? = some z) :
    InRange (literalKind lit.source.form) z ∧
    ExactValue ge e le m (indexed id lit.source ix) (intValue (literalKind lit.source.form) z) := by
  let i : Fin lit.source.count := ⟨n,by
    rw [← lit.source.values_length]
    exact (List.getElem?_eq_some_iff.mp atIndex).choose⟩
  have same := Option.some.inj (atIndex.symm.trans (element_at lit.source i))
  rw [same]
  exact ⟨ready.range i,(index_current lit ready fresh i ty eval).2.2⟩

/-- A one-past pointer is defined, but there is no memory access at that
address in the initialized global block, even for a single byte. -/
theorem one_past_unreadable (lit : CheckedStaticLiteral) (ready : Initialized ge id lit.source m b)
    (fresh : PTree.get id e = none) (ty : typeof ix = intType .u64)
    (eval : ExactValue ge e le m ix (.Vlong (longWord lit.source.count))) (v : val) :
    ¬eval_expr ge e le m (indexed id lit.source ix) v := by
  obtain ⟨unsigned, addr⟩ := address_exact lit ready.symbol fresh ty eval (Nat.le_refl _)
  intro run
  have read := Aggregate.read_required (deref_exact _ addr) run
  have mode := (element_layout ge.genv_cenv (literalKind lit.source.form) 0).mode
  cases read with
  | deref_loc_reference h | deref_loc_copy h => cases mode.symm.trans h
  | deref_loc_value c _ _ loaded =>
    rw [Mem.loadv, unsigned] at loaded
    let endPos := zOfInt (offset lit.source lit.source.count)
    have pos : 0 < intOfZ (size_chunk c) := CompCert4Lean.Common.Memdata.size_chunk_pos c
    have access := (Mem.load_valid_access _ _ _ _ _ loaded).1 endPos (by
      change intOfZ endPos ≤ intOfZ endPos ∧ intOfZ endPos <
        intOfZ (ZArith.BinInt.Z.add endPos (size_chunk c))
      rw [Aggregate.Layout.plus]
      omega)
    have out := ((ready.permissions _ _ _).mp access).1.2
    change intOfZ (zOfInt (offset lit.source lit.source.count)) <
      offset lit.source lit.source.values.length at out
    rw [intOfZ_zOfInt, lit.source.values_length] at out
    exact Int.lt_irrefl _ out

end LeanC.Native.Static
