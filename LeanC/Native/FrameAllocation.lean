import LeanC.Native.Certificate

namespace LeanC.Native
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Memtype
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Block index relative to the first allocation in this frame. -/
def frameBlock (first : block) (ordinal : Nat) : block :=
  match ordinal with
  | 0 => first
  | n+1 => frameBlock (PArith.BinPos.Pos.succ first) n

theorem frameBlock_number (first : block) (i : Nat) :
    posToNat (frameBlock first i) = posToNat first + i := by
  induction i generalizing first with
  | zero => rfl
  | succ n ih =>
    erw [frameBlock, ih, PArith.BinPos.Pos.posToNat_succ]
    omega

theorem frameBlock_injective {first : block} {i j : Nat}
    (eq : frameBlock first i = frameBlock first j) : i = j := by
  have h := congrArg posToNat eq
  erw [frameBlock_number, frameBlock_number] at h
  omega

theorem frame_fresh (m : mem) (n : Nat) : ¬Mem.valid_block m (frameBlock m.nextblock n) := by
  change ¬posToNat (frameBlock m.nextblock n) < posToNat m.nextblock
  erw [frameBlock_number]
  omega

/-- All current and maximal permissions on a freshly allocated local,
with an exact upper bound in bytes. -/
def ObjectExtent (m : mem) (b : block) (bytes : Int) : Prop :=
  ∀ ofs k p, Mem.perm m b ofs k p ↔ 0 ≤ intOfZ ofs ∧ intOfZ ofs < bytes

theorem allocate_frame (ge : genv) (e : env) (m : mem) (vars : List (ident × Ctypes.type)) :
    ∃ e' m', alloc_variables ge e m vars e' m' := by
  induction vars generalizing e m with
  | nil => exact ⟨_, _, .nil e m⟩
  | cons decl vars ih =>
    obtain ⟨id, ty⟩ := decl
    generalize h : Mem.alloc m .Z0 (Ctypes.sizeof ge.genv_cenv ty) = pair
    obtain ⟨m₁, b⟩ := pair
    obtain ⟨e', m', tail⟩ := ih (PTree.set id (b,ty) e) m₁
    exact ⟨_, _, .cons _ _ _ _ _ _ _ _ _ h tail⟩

variable {ge : genv} {e₀ e : env} {m₀ m : mem} {vars : List (ident × Ctypes.type)}
    {id : ident} {ty : Ctypes.type} {b : block}

theorem frame_block_count (run : alloc_variables ge e₀ m₀ vars e m) :
    m.nextblock = frameBlock m₀.nextblock vars.length := by
  induction run with
  | nil => rfl
  | cons _ _ _ _ _ _ _ _ _ alloc _ ih =>
    erw [List.length_cons, frameBlock, ih, Mem.nextblock_alloc _ _ _ _ _ alloc]

private theorem frame_lookup (run : alloc_variables ge e₀ m₀ vars e m)
    (absent : id ∉ vars.map Prod.fst) : PTree.get id e = PTree.get id e₀ := by
  induction run with
  | nil => rfl
  | cons =>
    rename_i ih
    simp only [List.map_cons, List.mem_cons, not_or] at absent
    erw [ih absent.2, PTree.gso _ _ absent.1]

theorem frame_keeps_block (run : alloc_variables ge e₀ m₀ vars e m) (valid : Mem.valid_block m₀ b) :
    Mem.valid_block m b ∧ ∀ ofs k p, Mem.perm m b ofs k p ↔ Mem.perm m₀ b ofs k p := by
  induction run with
  | nil => exact ⟨valid, fun _ _ _ => Iff.rfl⟩
  | cons _ _ _ _ _ _ _ _ _ alloc _ ih =>
    obtain ⟨hv, hp⟩ := ih (Mem.valid_block_alloc _ _ _ _ _ alloc _ valid)
    refine ⟨hv, fun ofs k p => (hp ofs k p).trans ⟨?_, Mem.perm_alloc_1 _ _ _ _ _ alloc _ _ _ _⟩⟩
    intro perm
    apply Mem.perm_alloc_4 _ _ _ _ _ alloc _ _ _ _ perm
    rintro rfl
    exact Mem.fresh_block_alloc _ _ _ _ _ alloc valid

theorem allocated_local (run : alloc_variables ge e₀ m₀ vars e m)
    (unique : (vars.map Prod.fst).Nodup) {n : Nat} (slot : vars[n]? = some (id,ty)) :
    let loc := frameBlock m₀.nextblock n
    PTree.get id e = some (loc,ty) ∧ Mem.valid_block m loc ∧
      ObjectExtent m loc (intOfZ (Ctypes.sizeof ge.genv_cenv ty)) := by
  induction run generalizing n with
  | nil => simp at slot
  | cons _ _ _ _ _ _ _ _ _ alloc tail ih =>
    obtain ⟨absent, uniq⟩ := List.nodup_cons.mp unique
    cases n with
    | zero =>
      simp only [List.getElem?_cons_zero, Option.some.injEq, Prod.mk.injEq] at slot
      obtain ⟨rfl, rfl⟩ := slot
      obtain ⟨live, perm⟩ := frame_keeps_block tail (Mem.valid_new_block _ _ _ _ _ alloc)
      dsimp only [frameBlock]
      erw [← Mem.alloc_result _ _ _ _ _ alloc, frame_lookup tail absent, PTree.gss]
      refine ⟨rfl, live, fun ofs k p => (perm ofs k p).trans ⟨Mem.perm_alloc_3 _ _ _ _ _ alloc _ _ _, ?_⟩⟩
      intro inside
      exact Mem.perm_implies _ _ _ _ _ _ (Mem.perm_alloc_2 _ _ _ _ _ alloc _ _ inside) (.perm_F_any _)
    | succ n =>
      have h := ih uniq (n := n) slot
      dsimp only at h
      erw [Mem.nextblock_alloc _ _ _ _ _ alloc] at h
      exact h

end LeanC.Native
