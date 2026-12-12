import LeanC.Clight.Objects
import LeanC.Native.ScalarExpr
import LeanC.Native.FrameRelease

namespace LeanC.Native
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Memtype
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open LeanC.Clight LeanC.Clight.ObjectModel

theorem scalar_layout (ce : Ctypes.composite_env) (d : ScalarDecl) :
    intOfZ (Ctypes.sizeof ce (scalarExprType d)) = scalarObjectBytes d.kind ∧
    intOfZ (Ctypes.alignof ce (scalarExprType d)) = scalarObjectBytes d.kind ∧
    0 < scalarObjectBytes d.kind ∧ Ctypes.complete_type ce (scalarExprType d) = true := by
  cases d with
  | floating fmt => cases fmt <;> exact ⟨rfl, rfl, by decide, rfl⟩
  | integer k =>
    cases k with
    | character => exact ⟨rfl, rfl, by decide, rfl⟩
    | fixed k => cases k <;> exact ⟨rfl, rfl, by decide, rfl⟩

theorem tempId_injective {i j : Nat} (eq : tempId i = tempId j) : i = j := by
  have h := congrArg posToNat eq
  unfold tempId at h
  rw [posToNat_posOfNat (by omega), posToNat_posOfNat (by omega)] at h
  omega

namespace Frame
def localDecl : FrameDecl → Option ScalarDecl
  | .localVar d => some d
  | .temp _ => none

def tempDecl : FrameDecl → Option ScalarDecl
  | .localVar _ => none
  | .temp d => some d

/-- Split Clight storage lists without renumbering source identifiers. -/
def declarations (select : FrameDecl → Option ScalarDecl) (start : Nat) :
    List FrameDecl → List (ident × Ctypes.type)
  | [] => []
  | head :: tail =>
    let rest := declarations select (start+1) tail
    match select head with
    | none => rest
    | some d => (tempId start, scalarExprType d) :: rest

def locals := declarations localDecl 0
def temps := declarations tempDecl 0

theorem declaration_origin (select : FrameDecl → Option ScalarDecl) (start : Nat)
    (ds : List FrameDecl) {id : ident} (member : id ∈ (declarations select start ds).map Prod.fst) :
    ∃ i d, id = tempId (start + i) ∧ ds[i]?.bind select = some d := by
  induction ds generalizing start with
  | nil => simp [declarations] at member
  | cons hd tl ih =>
    have tail (h : id ∈ (declarations select (start+1) tl).map Prod.fst) :
        ∃ i d, id = tempId (start+i) ∧ (hd::tl)[i]?.bind select = some d := by
      obtain ⟨i, d, eq, present⟩ := ih _ h
      exact ⟨i+1, d, by rw [eq, show start+1+i = start+(i+1) by omega], present⟩
    rw [declarations] at member
    cases found : select hd with
    | none => rw [found] at member; exact tail member
    | some d =>
      rw [found] at member
      rcases List.mem_cons.mp member with head | later
      · exact ⟨0,d,head,found⟩
      · exact tail later

theorem names_unique (select : FrameDecl → Option ScalarDecl) (start : Nat) (ds : List FrameDecl) :
    ((declarations select start ds).map Prod.fst).Nodup := by
  induction ds generalizing start with
  | nil => exact .nil
  | cons hd tl ih =>
    rw [declarations]
    cases select hd with
    | none => exact ih _
    | some d =>
      refine List.nodup_cons.mpr ⟨?_, ih _⟩
      intro member
      obtain ⟨i, _, eq, _⟩ := declaration_origin select (start+1) tl member
      have := tempId_injective eq
      omega

theorem disjoint (ds : List FrameDecl) (id : ident) (present : id ∈ (locals ds).map Prod.fst) :
    id ∉ (temps ds).map Prod.fst := by
  intro other
  obtain ⟨i, _, eq, hl⟩ := declaration_origin localDecl 0 ds present
  obtain ⟨j, _, eq', ht⟩ := declaration_origin tempDecl 0 ds other
  have same : i = j := Nat.add_left_cancel (tempId_injective (eq.symm.trans eq'))
  subst j
  cases x : ds[i]? with
  | none => simp [x] at hl
  | some d => cases d <;> simp [x, localDecl, tempDecl] at hl ht

def ordinal (ds : List FrameDecl) (i : Nat) := objectOrdinal (ds.map FrameDecl.entry) i

theorem local_nth (ds : List FrameDecl) (start : Nat) {i : Nat} {d : ScalarDecl}
    (here : ds[i]? = some (.localVar d)) :
    (declarations localDecl start ds)[ordinal ds i]? =
      some (tempId (start+i), scalarExprType d) := by
  induction ds generalizing i start with
  | nil => simp at here
  | cons hd tl ih =>
    cases i with
    | zero => cases here; rfl
    | succ i =>
      have next := ih (start+1) (i := i) here
      rw [show start+1+i = start+(i+1) by omega] at next
      cases hd <;> exact next

theorem block_count (ds : List FrameDecl) (start : Nat) :
    (declarations localDecl start ds).length = countObjects (ds.map FrameDecl.entry) := by
  induction ds generalizing start with
  | nil => rfl
  | cons hd tl ih =>
    cases hd with
    | localVar => exact congrArg Nat.succ (ih (start+1))
    | temp => exact ih (start+1)

end Frame
end LeanC.Native
