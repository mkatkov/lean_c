import LeanC.Native.FrameAllocation

namespace LeanC.Native
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Memtype
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers


variable {ge : genv} {e₀ e : env} {m₀ m : mem} {vars : List (ident × Ctypes.type)}
    {id : ident} {ty : Ctypes.type} {b : block}

private theorem origin (run : alloc_variables ge e₀ m₀ vars e m)
    (found : PTree.get id e = some (b,ty)) :
    PTree.get id e₀ = some (b,ty) ∨ (id,ty) ∈ vars := by
  induction run with
  | nil => exact .inl found
  | cons _ _ j _ _ _ _ _ _ _ _ ih =>
    rcases ih found with here | later
    · by_cases eq : id = j
      · subst id
        erw [PTree.gss] at here
        cases here
        exact .inr (.head _)
      · erw [PTree.gso _ _ eq] at here
        exact .inl here
    · exact .inr (.tail _ later)

theorem allocated_index (run : alloc_variables ge empty_env m₀ vars e m)
    (unique : (vars.map Prod.fst).Nodup) (found : PTree.get id e = some (b,ty)) :
    ∃ i, vars[i]? = some (id,ty) ∧ b = frameBlock m₀.nextblock i := by
  rcases origin run found with init | member
  · unfold empty_env at init
    erw [PTree.gempty] at init
    contradiction
  · obtain ⟨i, hi⟩ := List.mem_iff_getElem?.mp member
    have eq := (allocated_local run unique hi).1
    exact ⟨i, hi, (Prod.mk.inj (Option.some.inj (found.symm.trans eq))).1⟩

private theorem names_distinct {A : Type} {xs : List A}
    (h : CompCert4Lean.Lib.Coqlib.list_norepet xs) : xs.Nodup := by
  induction h with
  | nil => exact .nil
  | cons _ no _ ih => exact List.nodup_cons.mpr ⟨no, ih⟩

private theorem blocks_distinct (run : alloc_variables ge empty_env m₀ vars e m)
    (unique : (vars.map Prod.fst).Nodup) :
    ((blocks_of_env ge e).map Prod.fst).Nodup := by
  have keys := names_distinct (PTree.elements_keys_norepet e)
  unfold blocks_of_env
  erw [List.map_map]
  unfold List.Nodup at keys ⊢
  erw [List.pairwise_map] at keys ⊢
  refine keys.imp_of_mem ?_
  rintro ⟨i, b, t⟩ ⟨j, c, u⟩ left right ne same
  change b = c at same
  subst c
  obtain ⟨n, first, x⟩ := allocated_index run unique (PTree.elements_complete_proof _ _ _ left)
  obtain ⟨k, second, y⟩ := allocated_index run unique (PTree.elements_complete_proof _ _ _ right)
  have eq := frameBlock_injective (x.symm.trans y)
  subst k
  exact ne (Prod.mk.inj (Option.some.inj (first.symm.trans second))).1

private theorem free_ranges (rs : List (block × Z × Z)) (distinct : (rs.map Prod.fst).Nodup)
    (free : ∀ b lo hi, (b,lo,hi) ∈ rs → Mem.range_perm m b lo hi Cur Freeable) :
    ∃ released, Mem.free_list m rs = some released := by
  induction rs generalizing m with
  | nil => exact ⟨m, rfl⟩
  | cons range rest ih =>
    obtain ⟨b, lo, hi⟩ := range
    obtain ⟨absent, tail⟩ := List.nodup_cons.mp distinct
    obtain ⟨m₁, step⟩ := Mem.range_perm_free m b lo hi (free _ _ _ (.head _))
    erw [Mem.free_list.eq_2, step]
    apply ih tail (m := m₁)
    intro c low high member ofs inside
    have ne : c ≠ b := by
      rintro rfl
      exact absent (List.mem_map.mpr ⟨_, member, rfl⟩)
    exact Mem.perm_free_1 _ _ _ _ _ step _ _ _ _ (.inl ne) (free _ _ _ (.tail _ member) ofs inside)

/-- Clight releases blocks in environment enumeration order. The allocated
index theorem proves distinctness independently of this order. -/
theorem fresh_frame_releases {initialized : mem}
    (run : alloc_variables ge empty_env m₀ vars e m)
    (unique : (vars.map Prod.fst).Nodup)
    (kept : ∀ b off, ¬Mem.valid_block m₀ b → Mem.perm m b off Cur Freeable → Mem.perm initialized b off Cur Freeable) :
    ∃ released, Mem.free_list initialized (blocks_of_env ge e) = some released := by
  refine free_ranges _ (blocks_distinct run unique) ?_
  intro b lo hi member
  obtain ⟨⟨i,c,t⟩, item, eq⟩ := List.mem_map.mp member
  cases eq
  obtain ⟨n, slot, rfl⟩ := allocated_index run unique (PTree.elements_complete_proof _ _ _ item)
  exact fun ofs inside => kept _ _ (frame_fresh m₀ n) (((allocated_local run unique slot).2.2 ofs _ _).mpr inside)

theorem initialized_frame_releases {initialized : mem}
    (run : alloc_variables ge empty_env m₀ vars e m)
    (unique : (vars.map Prod.fst).Nodup)
    (kept : ∀ b off, Mem.perm m b off Cur Freeable → Mem.perm initialized b off Cur Freeable) :
    ∃ released, Mem.free_list initialized (blocks_of_env ge e) = some released := by
  exact fresh_frame_releases run unique (fun b off _ => kept b off)

theorem allocated_frame_releases (run : alloc_variables ge empty_env m₀ vars e m)
    (unique : (vars.map Prod.fst).Nodup) :
    ∃ released, Mem.free_list m (blocks_of_env ge e) = some released :=
  initialized_frame_releases run unique (fun _ _ h => h)

theorem local_released (ge : genv) (found : PTree.get id e = some (b,ty))
    (released : Mem.free_list m₀ (blocks_of_env ge e) = some m) (ofs : Z) k p
    (inside : 0 ≤ intOfZ ofs ∧ intOfZ ofs < intOfZ (Ctypes.sizeof ge.genv_cenv ty)) :
    ¬ Mem.perm m b ofs k p := by
  have item := PTree.elements_correct_proof _ _ found
  have member : (b, .Z0, Ctypes.sizeof ge.genv_cenv ty) ∈ blocks_of_env ge e :=
    List.mem_map.mpr ⟨_, item, rfl⟩
  intro perm
  exact (Mem.perm_free_list _ _ _ _ _ _ _ released perm).2 _ _ member inside

end LeanC.Native
