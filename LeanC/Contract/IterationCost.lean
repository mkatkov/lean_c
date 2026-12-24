import LeanC.Loop
import LeanC.Contract.Complexity

/-! Source costs of a counted assignment. The private cursor stays live
while evaluating both operands. A return and the function parameters
belong to the enclosing activation. As in BoundedScan the unit cursor
model counts initialization, each guard and each advance once. -/
namespace LeanC.IterationCost
open CExpr CResource

variable {scope : List Type} {α β : Type} [IsCType α] [IsCType β]
    (dst : CExpr (ScopedDraft scope) α) (src : CExpr (ScopedDraft scope) β)

def bodyWork : StepCost := dst.operationCost (storeRhs src) CExpr.work ⟨fun _ => 1⟩
def bodyCells : CellCost := dst.operationCost (storeRhs src) scratch CResource.zero

def iteration : StepCost := ⟨fun n => 1 + ((bodyWork dst src).val n + 1)⟩

def work : StepCost :=
  seqCombine ⟨fun _ => 2⟩ (forNDiagTime (fun _ => iteration dst src))

def cells : CellCost :=
  ⟨fun n => 1 + (forNDiagMem (fun _ => bodyCells dst src)).val n⟩

private theorem sum (t : StepCost) (n k : Nat) :
    forNTimeAux k (fun _ => t) n = k * t.val n := by
  induction k with
  | zero => simp [forNTimeAux]
  | succ k ih => rw [forNTimeAux,ih,Nat.succ_mul]

private theorem peak (m : CellCost) (n k : Nat) :
    forNMemAux k (fun _ => m) n = if k = 0 then 0 else m.val n := by
  induction k with
  | zero => rfl
  | succ k ih =>
    rw [forNMemAux,ih,ite_eq_right (Nat.succ_ne_zero _)]
    split <;> simp

theorem work_eq (n : Nat) :
    (work dst src).val n = 2 + n * (1 + ((bodyWork dst src).val n + 1)) :=
  congrArg (2 + ·) (sum (iteration dst src) n n)

theorem cells_eq (n : Nat) :
    (cells dst src).val n = 1 + (if n = 0 then 0 else (bodyCells dst src).val n) :=
  congrArg (1 + ·) (peak (bodyCells dst src) n n)

/-- Repetition raises the polynomial degree of the work by one.
Reusing scratch under one live slot preserves any quantitative memory class. -/
theorem polynomial {k : Nat} {M : Type} [HasQuantRep .memory M]
    (h : SourceRequirement.complexity (TimeComplexity_poly k) M
      (bodyWork dst src) (bodyCells dst src)) :
    SourceRequirement.complexity (TimeComplexity_poly (k+1)) M
      (work dst src) (cells dst src) := by
  constructor
  · obtain ⟨c,N,hc⟩ := (show BigO (bodyWork dst src).val (gpoly k) from h.1)
    refine ⟨2+(c+2),max N 1,fun n hn => ?_⟩
    obtain ⟨large,pos⟩ := Nat.max_le.mp hn
    have one : 1 ≤ n ^ k := Nat.pow_pos pos
    have bound := hc n large
    change (bodyWork dst src).val n ≤ c * max (n ^ k) 1 at bound
    rw [Nat.max_eq_left one] at bound
    change (work dst src).val n ≤ (2+(c+2)) * max (n ^ (k+1)) 1
    rw [work_eq,Nat.add_mul]
    apply Nat.add_le_add (Nat.le_mul_of_pos_right _ (Nat.le_max_right _ _))
    calc
      _ ≤ n * ((c+2) * n ^ k) := Nat.mul_le_mul_left _ (by rw [Nat.add_mul]; omega)
      _ = (c+2) * n ^ (k+1) := by rw [Nat.pow_succ,Nat.mul_comm n,Nat.mul_assoc]
      _ ≤ _ := Nat.mul_le_mul_left _ (Nat.le_max_left _ _)
  · obtain ⟨c,N,hc⟩ := (show BigO (bodyCells dst src).val
        (HasQuantRep.rep (axis := .memory) (α := M)) from h.2)
    refine ⟨1+c,N,fun n hn => ?_⟩
    change (cells dst src).val n ≤ (1+c) * max _ 1
    rw [cells_eq,Nat.add_mul]
    apply Nat.add_le_add (Nat.le_mul_of_pos_right _ (Nat.le_max_right _ _))
    split
    · apply Nat.zero_le
    · exact hc n hn

theorem linear_of_constant
    (h : SourceRequirement.complexity TimeComplexity_O1 MemoryComplexity_O1
      (bodyWork dst src) (bodyCells dst src)) :
    SourceRequirement.complexity (TimeComplexity_poly 1) MemoryComplexity_O1
      (work dst src) (cells dst src) :=
  polynomial dst src (k := 0) ⟨BigO.trans h.1 (bigO_one_le_poly 0),h.2⟩

/-- Uniform bounds suffice even when a call in an operand changes its
price with the extent. Use the same joint clause for the whole loop. -/
theorem linear_constant {t m : Nat}
    (time : ∀ n, (bodyWork dst src).val n ≤ t)
    (space : ∀ n, (bodyCells dst src).val n ≤ m) :
    SourceRequirement.complexity (TimeComplexity_poly 1) MemoryComplexity_O1
      (work dst src) (cells dst src) :=
  linear_of_constant dst src ⟨BigO.const_le_one _ time,BigO.const_le_one _ space⟩

/-- The failed guard is present even at extent zero. The fold also
interprets abstract resource paths in evaluation order. -/
def remaining {A : Type} (seq : A → A → A) (guard assignment advance : A) : Nat → A
  | 0 => guard
  | k+1 => seq guard (seq assignment (seq advance (remaining seq guard assignment advance k)))

def usage (n : Nat) : Usage := fun t m =>
  ∃ a b, remaining Usage.seq Usage.unit (dst.assignment src n) Usage.unit n a b ∧
    t = 1+a ∧ m = 1+b

theorem usage_fits (n : Nat) :
    (usage dst src n).Fits ((work dst src).val n) ((cells dst src).val n) := by
  have fit (k : Nat) :
      (remaining Usage.seq Usage.unit (dst.assignment src n) Usage.unit k).Fits
        (1 + k * (iteration dst src).val n)
        (if k = 0 then 0 else (bodyCells dst src).val n) := by
    have unit := Usage.exact_fits 1 0
    have body : (dst.assignment src n).Fits ((bodyWork dst src).val n) ((bodyCells dst src).val n) :=
      dst.assignment_fits src n
    induction k with
    | zero => simpa [remaining,Usage.unit] using unit
    | succ k ih =>
      rw [remaining,Nat.succ_mul,ite_eq_right (Nat.succ_ne_zero _)]
      apply (unit.seq (body.seq (unit.seq ih))).relax
      · unfold iteration
        dsimp
        omega
      · split <;> omega
  rw [work_eq,cells_eq]
  obtain ⟨⟨a,b,path⟩,fits⟩ := fit n
  refine ⟨⟨_,_,a,b,path,rfl,rfl⟩,?_⟩
  rintro _ _ ⟨x,y,run,rfl,rfl⟩
  exact ⟨by rw [show 2 = 1+1 from rfl,Nat.add_assoc]; exact Nat.add_le_add_left (fits run).1 1,
    Nat.add_le_add_left (fits run).2 1⟩

variable {R : Type} [CResourceType R] [CResource R]

def guard (p : SourceCharges R) := p.binary .lt CUInt64Type CUInt64Type CInt32Type

def advance (p : SourceCharges R) :=
  seqCombine (p.binary .add CUInt64Type CUInt64Type CUInt64Type) (p.store CUInt64Type)

def charges (n : Nat) : SourceCosts := fun p =>
  seqCombine (p.store CUInt64Type)
    (remaining seqCombine (guard p) (dst.operationCharges (storeRhs src) p) (advance p) n)

def paths (n : Nat) (law : SourceLaw R) (p : SourceCharges R) : Paths law :=
  seqCombine (.single (p.store CUInt64Type))
    (remaining seqCombine (.single (guard p)) (operationPaths law p dst (storeRhs src))
      (.single (advance p)) n)

theorem paths_fit (n : Nat) (law : SourceLaw R) (p : SourceCharges R) :
    (paths dst src n law p).Fits (charges dst src n p) := by
  apply Paths.Fits.seq (Paths.single_fits _)
  induction n with
  | zero => exact Paths.single_fits _
  | succ n ih =>
    exact (Paths.single_fits _).seq ((operationPaths_fits law p).seq ((Paths.single_fits _).seq ih))

/-- Charge this extent and every active context model. The caller
supplies definedness, agreement of the extent with the actual count,
and coverage of any called providers. -/
structure Admitted (ctx : ScopedDraft scope) (dst : CExpr (ScopedDraft scope) α)
    (src : CExpr (ScopedDraft scope) β) (n : Nat) : Prop where
  body : 0 < n → ResourceProof ctx dst (storeRhs src)
  accepted : ctx.requiresCost (work dst src) (cells dst src)
  additional : ctx.requiresResources (charges dst src n)

variable {dst src} {ctx : ScopedDraft scope} {n : Nat}
    {p : SourceCharges R} {law : SourceLaw R} {limit : R}

/-- Strengthen an admitted loop with a joint complexity clause, retaining
every installed resource requirement on the body and the loop. -/
theorem Admitted.linear (h : Admitted ctx dst src n)
    (constant : SourceRequirement.complexity TimeComplexity_O1 MemoryComplexity_O1
      (bodyWork dst src) (bodyCells dst src)) :
    Admitted (ctx.requiring (SourceRequirement.complexity (TimeComplexity_poly 1)
      MemoryComplexity_O1)) dst src n := by
  have body : SourceRequirement.complexity (TimeComplexity_poly 1) MemoryComplexity_O1
      (bodyWork dst src) (bodyCells dst src) :=
    ⟨BigO.trans constant.1 (bigO_one_le_poly 1),constant.2⟩
  exact ⟨fun pos => .derive ⟨(h.body pos).accepted,body⟩ (h.body pos).additional,
    ⟨h.accepted,linear_of_constant dst src constant⟩,h.additional⟩

theorem Admitted.limiting_iff :
    Admitted (ctx.limiting p law limit) dst src n ↔
      Admitted ctx dst src n ∧
      (0 < n → law.covers (dst.operationCharges (storeRhs src) p) limit) ∧
      law.covers (charges dst src n p) limit := by
  constructor
  · intro h
    exact ⟨⟨fun pos => ((ResourceProof.limiting_iff _ _).mp (h.body pos)).1,
      h.accepted,h.additional.1⟩,fun pos => (h.body pos).additional.2,h.additional.2⟩
  · rintro ⟨h,body,all⟩
    exact ⟨fun pos => (ResourceProof.limiting_iff _ _).mpr ⟨h.body pos,body pos⟩,
      h.accepted,h.additional,all⟩

theorem Admitted.paths (h : Admitted (ctx.limiting p law limit) dst src n) :
    (IterationCost.paths dst src n law p).Fits limit :=
  (paths_fit dst src n law p).weaken h.additional.2

end LeanC.IterationCost
