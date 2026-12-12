import LeanC.Native.HeapCalls

namespace LeanC.Native.Heap
open LeanC.Native.Resource LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Memtype CompCert4Lean.Common.Memdata
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Events
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (memory_chunk Mptr ident)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Integers CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

private abbrev plusZ := ZArith.BinInt.Z.add
private theorem plusNat (i j : Nat) :
    plusZ (zOfInt i) (zOfInt j) = zOfInt (i + j : Nat) := by
  change zOfInt (intOfZ (zOfInt i) + intOfZ (zOfInt j)) = _
  rw [intOfZ_zOfInt,intOfZ_zOfInt,Int.natCast_add]

variable {m next after : mem} {src dst : block} {old new n i : Nat}

/-- A byte-for-byte guarantee includes uninitialized memory and
fragments. A scalar read still needs its alignment and value proof. -/
def Copied (m : mem) (src : block) (after : mem) (dst : block) (n : Nat) :=
  ∀ i : Nat, i < n → Mem.loadbytes after dst (zOfInt i) (zOfInt 1) =
    Mem.loadbytes m src (zOfInt i) (zOfInt 1)

theorem Copied.range (copy : Copied m src after dst n) {len : Nat} (fits : i + len ≤ n)
    {data : List memval} (read : Mem.loadbytes m src (zOfInt i) (zOfInt len) = some data) :
    Mem.loadbytes after dst (zOfInt i) (zOfInt len) = some data := by
  induction len generalizing data with
  | zero =>
    exact (Mem.loadbytes_empty after dst (zOfInt i) .Z0 (Int.le_refl 0)).trans
      ((Mem.loadbytes_empty m src (zOfInt i) .Z0 (Int.le_refl 0)).symm.trans read)
  | succ len ih =>
    rw [← plusNat len 1] at read ⊢
    have pos : 0 ≤ intOfZ (zOfInt len) := by rw [intOfZ_zOfInt]; omega
    obtain ⟨front,last,a,b,rfl⟩ := Mem.loadbytes_split _ _ _ _ _ _ read pos (show (0 : Int) ≤ 1 by decide)
    refine Mem.loadbytes_concat after dst (zOfInt i) (zOfInt len) (zOfInt 1) front last (ih (by omega) a) ?_ pos (show (0 : Int) ≤ 1 by decide)
    change Mem.loadbytes m src (plusZ (zOfInt i) (zOfInt len)) (zOfInt 1) = some last at b
    change Mem.loadbytes after dst (plusZ (zOfInt i) (zOfInt len)) (zOfInt 1) = some last
    rw [plusNat i len] at b ⊢
    rw [copy _ (by omega),b]

theorem Copied.chunk (copy : Copied m src after dst n) {c : memory_chunk} {v : val}
    (fits : (i : Int) + intOfZ (size_chunk c) ≤ n)
    (read : Mem.load c m src (zOfInt i) = some v) :
    Mem.load c after dst (zOfInt i) = some v := by
  obtain ⟨data,raw,value⟩ := Mem.load_loadbytes _ _ _ _ _ read
  have positive : 0 < intOfZ (size_chunk c) := size_chunk_pos c
  have same : zOfInt (intOfZ (size_chunk c)).toNat = size_chunk c := by
    rw [Int.toNat_of_nonneg (by omega),zOfInt_intOfZ]
  have moved := copy.range (i := i) (len := (intOfZ (size_chunk c)).toNat) (by omega)
    (data := data) (by rw [same]; exact raw)
  rw [same] at moved
  rw [value]
  exact Mem.loadbytes_load _ _ _ _ _ moved (Mem.load_valid_access _ _ _ _ _ read).2

/-- Nothing outside the destination prefix is overwritten. -/
def Outside (dst : block) (n : Nat) (b : block) (o : Z) :=
  b ≠ dst ∨ (n : Int) ≤ intOfZ o ∨ intOfZ o < 0

theorem outside_other (h : Mem.unchanged_on (Outside dst n) m after) :
    Mem.unchanged_on (Other dst) m after :=
  Mem.unchanged_on_implies _ _ _ _ h (fun _ _ ne _ => .inl ne)

theorem copy_one (se : Senv.t) (source : Region m src old) (dest : Region m dst new)
    (apart : src ≠ dst) (a : i < old) (b : i < new) :
    ∃ next, ExactCall (extcall_memcpy_sem (zOfInt 1) (zOfInt 1)) se
      [.Vptr dst (sizeWord i),.Vptr src (sizeWord i)] m .Vundef next ∧
      Region next dst new ∧ Mem.unchanged_on (Outside dst (i+1)) m next ∧
      Mem.loadbytes next dst (zOfInt i) (zOfInt 1) = Mem.loadbytes m src (zOfInt i) (zOfInt 1) := by
  have perm (byte : Z) (inside :  intOfZ (zOfInt i) ≤ intOfZ byte ∧
      intOfZ byte < intOfZ (plusZ (zOfInt i) (zOfInt 1))) :
      intOfZ byte = i := by
    rw [Layout.plus,intOfZ_zOfInt] at inside
    change _ ∧ intOfZ byte < (i : Int) + 1 at inside
    omega
  have ok : ∃ data, Mem.loadbytes m src (zOfInt i) (zOfInt 1) = some data := by
    unfold Mem.loadbytes
    cases Mem.range_perm_dec m src (zOfInt i) (plusZ (zOfInt i) (zOfInt 1)) .Cur .Readable with
    | left => exact ⟨_,rfl⟩
    | right no =>
      apply False.elim (no ?_)
      intro byte inside
      exact (source.permission _ _ _).mpr (by rw [perm byte inside]; omega)
  obtain ⟨data,load⟩ := ok
  have len : data.length = 1 := Mem.loadbytes_length _ _ _ _ _ load
  have writable : Mem.range_perm m dst (zOfInt i) (plusZ (zOfInt i) (zOfInt data.length)) .Cur .Writable := by
    rw [len]
    intro byte inside
    exact (dest.permission _ _ _).mpr (by rw [perm byte inside]; omega)
  obtain ⟨next,store⟩ := Mem.range_perm_storebytes _ _ _ _ writable
  refine ⟨next,silent_call (extcall_memcpy_ok _ _) ?_,⟨dest.fits,
    Mem.storebytes_valid_block_1 _ _ _ _ _ store _ dest.valid,?_,?_⟩,?_,?_⟩
  · have unsigned := size_exact (Nat.le_trans (Nat.le_of_lt a) source.fits)
    have aligned : ∀ _ : 0 < (1 : Int), ∃ k, Ptrofs.unsigned (sizeWord i) =
        zOfInt (1 * intOfZ k) := fun _ => ⟨_,by rw [Int.one_mul,zOfInt_intOfZ]⟩
    refine .extcall_memcpy_sem_intro _ _ _ _ _ data _ (.inl rfl) (show (0 : Int) ≤ 1 by decide)
      ⟨zOfInt 1,rfl⟩ aligned aligned (.inl apart) ?_ ?_
    · rw [unsigned]; exact load
    · rw [unsigned]; exact store
  · exact fun off k p => Iff.trans ⟨Mem.perm_storebytes_2 _ _ _ _ _ store _ _ _ _,
      Mem.perm_storebytes_1 _ _ _ _ _ store _ _ _ _⟩ (dest.permission _ _ _)
  · have nonneg : 0 ≤ intOfZ (zOfInt i) := by rw [intOfZ_zOfInt]; omega
    rw [Mem.load_storebytes_other _ _ _ _ _ store Mptr dst header (.inr (.inl nonneg))]
    exact dest.size
  · apply Mem.storebytes_unchanged_on _ _ _ _ _ _ store
    intro byte inside no
    rw [len] at inside
    have eq := perm byte inside
    rcases no with ne|h|h
    · exact ne rfl
    · omega
    · omega
  · have h := Mem.loadbytes_storebytes_same _ _ _ _ _ store
    rw [len] at h
    exact h.trans load.symm

theorem outside_step (first : Mem.unchanged_on (Outside dst (n+1)) m next)
    (rest : Mem.unchanged_on (Outside dst n) next after) :
    Mem.unchanged_on (Outside dst (n+1)) m after := by
  apply Mem.unchanged_on_trans _ _ _ _ first
  refine Mem.unchanged_on_implies _ _ _ _ rest ?_
  rintro _ _ (different | later | negative) _
  · exact .inl different
  · exact .inr (.inl (by omega))
  · exact .inr (.inr negative)

theorem Copied.step (copy : Copied next src after dst n) (apart : src ≠ dst)
    (source : Region m src old) (dest : Region next dst new)
    (first : Mem.unchanged_on (Outside dst (n+1)) m next)
    (rest : Mem.unchanged_on (Outside dst n) next after)
    (last : Mem.loadbytes next dst (zOfInt n) (zOfInt 1) = Mem.loadbytes m src (zOfInt n) (zOfInt 1)) :
    Copied m src after dst (n+1) := by
  intro j hj
  rcases Nat.lt_or_eq_of_le (Nat.le_of_lt_succ hj) with h | rfl
  · exact (copy j h).trans
      (Mem.loadbytes_unchanged_on_1 _ _ _ _ _ _ first source.valid (fun _ _ => .inl apart))
  · refine Eq.trans (Mem.loadbytes_unchanged_on_1 _ _ _ _ _ _ rest dest.valid ?_) last
    intro byte inside
    exact .inr (.inl (by rw [← intOfZ_zOfInt (j : Int)]; exact inside.1))

end LeanC.Native.Heap
