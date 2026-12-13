import LeanC.Native.StaticStorage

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

variable {ge ge' : genv} {id : ident} {s : StaticLiteral} {m after : mem} {b : block}
    {e₀ e : env} {vars : List (ident × Ctypes.type)}

theorem preserves_entry (run : alloc_variables ge e₀ m vars e after) (P : block → Z → Prop) :
    Mem.unchanged_on P m after := by
  induction run with
  | nil => exact Mem.unchanged_on_refl _ _
  | cons _ _ _ _ _ _ _ _ _ allocated _ ih =>
    exact Mem.unchanged_on_trans _ _ _ _ (Mem.alloc_unchanged_on _ _ _ _ _ _ allocated) ih

theorem unshadowed (run : alloc_variables ge empty_env m vars e after)
    (fresh : id ∉ vars.map Prod.fst) : PTree.get id e = none := by
  rw [frame_lookup run fresh]
  exact PTree.gempty _ _

theorem preserves_release {entries : List (block × Z × Z)}
    (released : Mem.free_list m entries = some after)
    (P : block → Z → Prop) (safe : ∀ b off, P b off → ¬Mem.perm m b off .Cur .Freeable) :
    Mem.unchanged_on P m after := by
  induction entries generalizing m with
  | nil =>
    cases released
    exact Mem.unchanged_on_refl _ _
  | cons item rest ih =>
    obtain ⟨loc, lo, hi⟩ := item
    erw [Mem.free_list] at released
    split at released
    · contradiction
    · rename_i next freed
      apply Mem.unchanged_on_trans P m next after
      · exact Mem.free_unchanged_on _ _ _ _ _ _ freed (fun off range keep =>
          safe loc off keep (Mem.free_range_perm _ _ _ _ _ freed off range))
      · apply ih released
        intro b off keep perm
        exact safe b off keep (Mem.perm_free_3 _ _ _ _ _ freed b off _ _ perm)

variable {contents : Fin s.count → Int}

theorem Initialized.preserve (lit : Initialized ge id s m b contents)
    (same : Mem.unchanged_on (fun loc _ => loc = b) m after) : Initialized ge id s after b contents where
  symbol := lit.symbol
  definition := lit.definition
  valid := Mem.valid_block_unchanged_on _ _ _ _ same lit.valid
  permissions off k p := (same.unchanged_on_perm b off k p rfl lit.valid).symm.trans (lit.permissions off k p)
  range := lit.range
  read item := Mem.load_unchanged_on _ _ _ _ _ _ _ same (fun _ _ => rfl) (lit.read item)

theorem Initialized.enter (lit : Initialized ge id s m b contents) (run : alloc_variables ge' e₀ m vars e after) :
    Initialized ge id s after b contents :=
  lit.preserve (preserves_entry run _)

theorem Initialized.release (lit : Initialized ge id s m b contents) {entries : List (block × Z × Z)}
    (released : Mem.free_list m entries = some after) : Initialized ge id s after b contents := by
  apply lit.preserve
  apply preserves_release released
  rintro _ off rfl perm
  have denied := ((lit.permissions off _ _).mp perm).2
  unfold access at denied
  split at denied <;> cases denied

end LeanC.Native.Static
