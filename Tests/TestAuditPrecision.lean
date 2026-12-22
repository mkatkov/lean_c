import Tests.TestStorageComposition
import Tests.TestLibcLimits

/-!
Test optional numerical limits on the existing bounded scan. A hypothetical
recorder samples each byte load and cursor write. One sample takes three
recorder ticks and appends two bytes, with one extra byte of workspace
during the append. These are model parameters of an isolated source test.
No instrumentation is inserted and there is no hardware claim.
-/
namespace Tests.PrecisionAudit
open LeanC LeanC.BoundedScan LeanC.Native.Resource
open CResource (seqCombine branchCombine zero)
open TestStorageComposition (storageLaw logReads)
open Examples.CopyIndex (countLaw)
open LeanC.LibcLimits LeanC.LibcMemchr

def preciseTime : SourceCharges ExactCount :=
  { loads with load := fun _ => ⟨3⟩, store := fun _ => ⟨3⟩ }

def bytes (peak kept : Nat) : Storage := ⟨⟨fun _ => peak⟩, ⟨fun _ => kept⟩⟩

def preciseMemory : SourceCharges Storage :=
  { logReads with
    variableAt := fun _ _ => zero,
    load := fun _ => bytes 3 2, store := fun _ => bytes 3 2 }

/-- These two models observe the same operations. Derive the recurrence
from the existing fold, including initialization on the empty path. -/
private theorem next {R : Type} [CResourceType R] [CResource R]
    (p : SourceCharges R) (record : R)
    (probe : probeExpr.operationCharges none p = record)
    (store : p.store CUInt64Type = record)
    (guard : p.binary .lt CUInt64Type CUInt64Type CInt32Type = zero)
    (add : p.binary .add CUInt64Type CUInt64Type CUInt64Type = zero)
    (ret : p.returning 0 = zero)
    (seq : ∀ a : R, seqCombine zero a = a)
    (branch : ∀ a : R, branchCombine zero a = a) (n : Nat) :
    charges probeExpr (n+1) p =
      seqCombine record (seqCombine record (charges probeExpr n p)) := by
  change seqCombine (p.store CUInt64Type)
    (seqCombine (p.binary .lt CUInt64Type CUInt64Type CInt32Type)
      (seqCombine (probeExpr.operationCharges none p)
        (branchCombine (p.returning 0) (seqCombine
          (seqCombine (p.binary .add CUInt64Type CUInt64Type CUInt64Type) (p.store CUInt64Type))
          (remaining probeExpr p n))))) =
    seqCombine record (seqCombine record (seqCombine (p.store CUInt64Type) (remaining probeExpr p n)))
  rw [probe,store,guard,add,ret,seq,seq,branch]

theorem ticks (n : Nat) : (charges probeExpr n preciseTime).val = 6*n+3 := by
  induction n with
  | zero => rfl
  | succ n ih =>
    rw [next preciseTime ⟨3⟩ rfl rfl rfl rfl rfl
      (fun a => congrArg ExactCount.mk (Nat.zero_add a.val))
      (fun a => congrArg ExactCount.mk (Nat.zero_max a.val))]
    change 3 + (3 + (charges probeExpr n preciseTime).val) = _
    omega

private theorem empty_seq (a : Storage) : seqCombine zero a = a := by
  rcases a with ⟨⟨p⟩,⟨r⟩⟩
  change Storage.mk ⟨fun n => max 0 (0+p n)⟩ ⟨fun n => 0+r n⟩ = _
  simp

private theorem empty_branch (a : Storage) : branchCombine zero a = a := by
  rcases a with ⟨⟨p⟩,⟨r⟩⟩
  change Storage.mk ⟨fun n => max 0 (p n)⟩ ⟨fun n => max 0 (r n)⟩ = _
  simp

theorem footprint (n : Nat) : charges probeExpr n preciseMemory = bytes (4*n+3) (4*n+2) := by
  induction n with
  | zero => rfl
  | succ n ih =>
    rw [next preciseMemory (bytes 3 2) rfl rfl rfl rfl rfl empty_seq empty_branch,ih]
    change bytes (max 3 (2 + max 3 (2 + (4*n+3)))) (2 + (2 + (4*n+2))) = _
    congr 1 <;> omega

def budget (n work cells reads time peak kept : Nat) :=
  ((limits n work cells reads).limiting preciseTime countLaw ⟨time⟩).limiting
    preciseMemory storageLaw (bytes peak kept)

/-- The two additional limits preserve all three earlier checks.
This equivalence states exact thresholds for admission. -/
theorem admission (n work cells reads time peak kept : Nat) :
    Admitted (budget n work cells reads time peak kept) probeExpr n ↔
      3 + n*10 ≤ work ∧ 1 ≤ cells ∧ n ≤ reads ∧
      6*n+3 ≤ time ∧ 4*n+3 ≤ peak ∧ 4*n+2 ≤ kept := by
  rw [budget,Admitted.limiting_iff,Admitted.limiting_iff,admission_iff,footprint]
  change (((_ ∧ _ ∧ _) ∧ (0 < n → 3 ≤ time) ∧ (charges probeExpr n preciseTime).val ≤ time) ∧
    (0 < n → ∀ _ : Nat, 3 ≤ peak ∧ 2 ≤ kept) ∧
    (∀ _ : Nat, 4*n+3 ≤ peak ∧ 4*n+2 ≤ kept)) ↔ _
  rw [ticks]
  simp only [forall_const]
  omega

/-- A uniform bound can be attained. Check the selected path separately
from checking the arithmetic cap. -/
def observed {R : Type} [CResourceType R] [CResource R]
    (law : SourceLaw R) (p : SourceCharges R) (hit : Bool) (tr : List Nat) :=
  seqCombine (p.store CUInt64Type) (selected law p
    (fun _ => probeExpr.operationCharges none p) hit tr)

/-- The byte comparison uses no calls or conditional arms. Its aggregate
price is also one of the allowed evaluation paths under either model. -/
private theorem paid {R : Type} [CResourceType R] [CResource R]
    (law : SourceLaw R) (p : SourceCharges R) :
    (CExpr.operationPaths law p probeExpr none).has (probeExpr.operationCharges none p) := by
  repeat' first
    | rfl
    | refine Or.inl ?_
    | refine ⟨_,_,?_,?_,rfl⟩

/-- All admitted paths fit both extra limits, including early exits. -/
theorem selected_bounds {n work cells reads time peak kept : Nat}
    (ok : Admitted (budget n work cells reads time peak kept) probeExpr n)
    {q : Fin n → Option Unit} {r tr} (v : Visits q 0 r tr) :
    (observed countLaw preciseTime r.isSome tr).val ≤ time ∧
    storageLaw.covers (observed storageLaw preciseMemory r.isSome tr) (bytes peak kept) := by
  unfold budget at ok
  have first := (Admitted.limiting_iff.mp ok).1
  exact ⟨first.paths v (fun _ => probeExpr.operationCharges none preciseTime)
      (fun _ _ => paid _ _),
    ok.paths v (fun _ => probeExpr.operationCharges none preciseMemory) (fun _ _ => paid _ _)⟩

private theorem exhausted {R : Type} [CResourceType R] [CResource R]
    (law : SourceLaw R) (p : SourceCharges R)
    (path : ∀ a, law.selected a = a)
    (branch : ∀ a, branchCombine (p.returning 0) a = a)
    (tr : List Nat) :
    observed law p false tr = charges probeExpr tr.length p := by
  have h : selected law p (fun _ => probeExpr.operationCharges none p) false tr =
      remaining probeExpr p tr.length := by
    induction tr with
    | nil => rfl
    | cons _ _ ih =>
      simp only [selected, Bool.false_and, Bool.false_eq_true, ite_false,
        List.length_cons,remaining,branch,path,ih]
  unfold observed charges
  rw [h]

open LeanC.LibcScan

/-- Searching all-zero bytes for one reaches both limits on the same
source history, including when the slice is empty. -/
theorem attained (n : Nat) :
    Visits (matchByte (n := n) (fun _ => 0) 1) 0 none (List.range n) ∧
    (observed countLaw preciseTime false (List.range n)).val = 6*n+3 ∧
    observed storageLaw preciseMemory false (List.range n) = bytes (4*n+3) (4*n+2) := by
  refine ⟨?_,?_,?_⟩
  · have v := complete (matchByte (n := n) (fun _ => 0) 1)
    cases eq : scan (matchByte (n := n) (fun _ => 0) 1) 0 with
    | none => rw [eq] at v; exact v
    | some x =>
      rw [eq] at v
      have impossible := v.spec.2.1.2.1
      change (none : Option Unit) = some _ at impossible
      contradiction
  · rw [exhausted _ _ (fun _ => rfl)
      (fun a => congrArg ExactCount.mk (Nat.zero_max a.val)),List.length_range,ticks]
  · rw [exhausted _ _ (fun _ => rfl) empty_branch,List.length_range,footprint]

/-- On a hit, the first load follows initialization with no increment. -/
theorem early :
    Visits (matchByte (n := 1) (fun _ => 1) 1) 0 (some (⟨0,by decide⟩,())) [0] ∧
    (observed countLaw preciseTime true [0]).val = 6 ∧
    observed storageLaw preciseMemory true [0] = bytes 5 4 :=
  ⟨.hit ⟨0,by decide⟩ () rfl,rfl,rfl⟩

end Tests.PrecisionAudit
