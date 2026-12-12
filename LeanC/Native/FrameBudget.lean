import LeanC.Native.FrameRelease
import LeanC.Native.Resources
import LeanC.Native.StaticLifetime

namespace LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Memtype
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps

variable {g : genv} {e e₀ : env} {m allocated initialized after : mem}
    {vars : List (ident × Ctypes.type)} {b : block} {off : Z}

def frameBytes (g : genv) (vars : List (ident × Ctypes.type)) : Nat :=
  (vars.map fun entry => (intOfZ (Ctypes.sizeof g.genv_cenv entry.2)).toNat).sum

theorem Extra.allocation {hi : Z} (run : Mem.alloc m .Z0 hi = (allocated,b)) :
    Extra m allocated (intOfZ hi).toNat := by
  intro bytes unique all
  let addr := fun i : Nat => (b,zOfInt (i : Int))
  let region := (List.range (intOfZ hi).toNat).map addr
  have len : region.length = (intOfZ hi).toNat := by rw [List.length_map,List.length_range]
  rw [← len]
  apply unique.length_le_of_subset
  rintro ⟨loc,ofs⟩ h
  obtain ⟨perm,absent⟩ := all _ h
  have eq : loc = b := by
    by_cases same : loc = b
    · exact same
    exact (absent (Mem.perm_alloc_4 _ _ _ _ _ run _ _ _ _ perm same)).elim
  subst loc
  have range := Mem.perm_alloc_3 _ _ _ _ _ run _ _ _ perm
  change 0 ≤ intOfZ ofs ∧ intOfZ ofs < intOfZ hi at range
  refine List.mem_map.mpr ⟨(intOfZ ofs).toNat,List.mem_range.mpr (by omega),?_⟩
  unfold addr
  rw [Int.toNat_of_nonneg range.1,zOfInt_intOfZ]

theorem Extra.frame (run : alloc_variables g e₀ m vars e allocated) :
    Extra m allocated (frameBytes g vars) := by
  induction run with
  | nil => exact .same _
  | cons _ _ _ _ _ _ _ _ _ alloc _ ih =>
    exact (Extra.allocation alloc).trans ih

/-- A new permission must come from one of the frame declarations.
Uniqueness is needed to recover the corresponding environment binding. -/
private theorem new_local (run : alloc_variables g e₀ m vars e allocated)
    (unique : (vars.map Prod.fst).Nodup)
    (new : Mem.perm allocated b off Cur Nonempty) (absent : ¬Mem.perm m b off Cur Nonempty) :
    ∃ id ty, PTree.get id e = some (b,ty) ∧
      0 ≤ intOfZ off ∧ intOfZ off < intOfZ (Ctypes.sizeof g.genv_cenv ty) := by
  induction run with
  | nil => contradiction
  | cons _ _ id ty _ _ block _ _ alloc tail ih =>
    obtain ⟨fresh,nodup⟩ := List.nodup_cons.mp unique
    by_cases same : b = block
    · subst block
      have kept := frame_keeps_block tail (Mem.valid_new_block _ _ _ _ _ alloc)
      have perm := (kept.2 off _ _).mp new
      exact ⟨id,ty,(frame_lookup tail fresh).trans (PTree.gss _ _ _),
        Mem.perm_alloc_3 _ _ _ _ _ alloc _ _ _ perm⟩
    · exact ih nodup new (fun p => absent (Mem.perm_alloc_4 _ _ _ _ _ alloc _ _ _ _ p same))

theorem Extra.released (run : alloc_variables g empty_env m vars e allocated)
    (unique : (vars.map Prod.fst).Nodup)
    (noGrowth : Extra allocated initialized 0)
    (free : Mem.free_list initialized (blocks_of_env g e) = some after) : Extra m after 0 := by
  intro bytes distinct all
  apply Extra.same m bytes distinct
  intro a present
  obtain ⟨perm,absent⟩ := all a present
  have atExit := (Mem.perm_free_list _ _ _ _ _ _ _ free perm).1
  have atStart : live allocated a := by
    by_cases h : live allocated a
    · exact h
    have bad := noGrowth [a] (by simp) (by
      intro item hi
      rw [List.mem_singleton.mp hi]
      exact ⟨atExit,h⟩)
    exact False.elim (Nat.not_succ_le_zero _ bad)
  obtain ⟨id,ty,found,inside⟩ := new_local run unique atStart absent
  exact (local_released g found free a.2 _ _ inside perm).elim

/-- All memory that belonged to the caller is outside the released
blocks. The theorem is independent of the environment enumeration. -/
theorem frame_release_unchanged (run : alloc_variables g empty_env m vars e allocated)
    (unique : (vars.map Prod.fst).Nodup)
    (free : Mem.free_list initialized (blocks_of_env g e) = some after) :
    Mem.unchanged_on (fun b _ => Mem.valid_block m b) initialized after := by
  have apart : ∀ b lo hi, (b,lo,hi) ∈ blocks_of_env g e → ¬Mem.valid_block m b := by
    intro b lo hi member
    obtain ⟨⟨id,block,ty⟩,item,eq⟩ := List.mem_map.mp member
    cases eq
    obtain ⟨n,_,rfl⟩ := allocated_index run unique (PTree.elements_complete_proof _ _ _ item)
    exact frame_fresh m n
  generalize blocks_of_env g e = blocks at free apart
  induction blocks generalizing initialized with
  | nil =>
    cases free
    exact Mem.unchanged_on_refl _ _
  | cons item rest ih =>
    obtain ⟨loc,lo,hi⟩ := item
    erw [Mem.free_list] at free
    split at free
    · contradiction
    · rename_i mid released
      exact Mem.unchanged_on_trans _ _ _ _
        (Mem.free_unchanged_on _ _ _ _ _ _ released (fun _ _ => apart _ _ _ (.head _)))
        (ih free (fun b l h present => apart b l h (.tail _ present)))

end LeanC.Native.Resource
