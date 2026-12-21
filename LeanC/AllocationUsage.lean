import LeanC.ControlConstruction
import LeanC.Storage
import LeanC.HeapAccounting

/-! The size parameter is the requested number of scalar elements.
The standard source model counts a reserve and a release as one abstract
operation each. A resize copies the common byte prefix, charging one
read and one write per byte. Allocator internals require another model. -/
namespace LeanC.Native.Heap.Usage
open LeanC.Clight LeanC.Native.Resource
open LeanC.CExpr (Usage)
open LeanC.CExpr.Usage (exactCost exact_fits)

variable {scope : List Type} {sz : CIntSize} {sg : Bool}
    {g : CExpr (ScopedDraft scope) (CIntType sz sg)} {p : Control g}
    {env : IntegerBindings} {test : Int} {tests : Nat} {a b : IntegerDecl}

/-- The guard is always evaluated. Operands and the primitive request
belong only to the admitted branch. Each resource supplies its own join. -/
def guarded {R : Type} [CResourceType R] [CResource R] (guardCost body : R) : R :=
  CResource.seqCombine guardCost (CResource.branchCombine body CResource.zero)

/-- The size function bounds granted counts at the caller's size.
The model prices a reservation up to that bound, including conversion
and scaling. Both the guard and the count use the original expressions. -/
def freshCharges (_p : Control g) (y : IntegerTerm (ScopedDraft scope) b)
    (d : ScalarDecl) (capacity : Nat → Nat) : SourceCosts := fun prices =>
  guarded (g.operationCharges none prices)
    (CResource.seqCombine (y.expr.operationCharges none prices) (prices.reserve d.type capacity))

/-- The old pointer is a source operand. The granted path uses it to
copy and retire the original object. Each model must cover all possible
prefix lengths up to the byte capacity of the new allocation. -/
def resizeCharges {prev : ScalarDecl} (_p : Control g)
    (base : CVarRef (ScopedDraft scope) (CPointerType prev.type))
    (x : IntegerTerm (ScopedDraft scope) a) (y : IntegerTerm (ScopedDraft scope) b)
    (d : ScalarDecl) (capacity : Nat → Nat) : SourceCosts := fun prices =>
  guarded (g.operationCharges none prices)
    (CResource.seqCombine (x.expr.operationCharges none prices)
      (CResource.seqCombine (y.expr.operationCharges none prices)
        (CResource.seqCombine ((CExpr.var base).operationCharges none prices)
          (CResource.seqCombine (prices.reserve d.type capacity)
            (CResource.seqCombine (prices.copyPrefix prev.type d.type (fun n => offset d (capacity n)))
              (prices.release prev.type))))))

def releaseCharges {prev : ScalarDecl} (base : CVarRef (ScopedDraft scope) (CPointerType prev.type)) :
    SourceCosts := fun prices =>
  CResource.seqCombine ((CExpr.var base).operationCharges none prices) (prices.release prev.type)

def paths (p : Control g) (env : IntegerBindings) (test : Int) (n : Nat) (body : Usage) :=
  (p.pathCost env n).seq (if test = 0 then .unit else body.seq .unit)

private theorem guarded_fits {n t m : Nat} {body : Usage}
    (run : Control.EvalIn env p test tests) (yes : body.Fits t m) :
    (paths p env test n body).Fits
      ((g.resource CExpr.work).val n + (max t 0 + 1))
      (max ((g.resource CExpr.scratch).val n) (max m 0)) := by
  unfold paths
  split
  · exact (run.path_bounds n).seq ((exact_fits 1 0).relax (by omega) (by omega))
  · exact (run.path_bounds n).seq (yes.op.relax (by omega) (by omega))

def temporary {α : Type} [IsCType α] (e : CExpr (ScopedDraft scope) α) : Storage :=
  ⟨e.resource CExpr.scratch,CResource.zero⟩

def reserve : Storage := ⟨⟨id⟩,⟨id⟩⟩

def freshWork (_p : Control g) (y : IntegerTerm (ScopedDraft scope) b) : StepCost :=
  guarded (g.resource CExpr.work)
    (CResource.seqCombine (y.expr.resource CExpr.work) ⟨fun _ => 3⟩)

def freshSpace (_p : Control g) (y : IntegerTerm (ScopedDraft scope) b) : Storage :=
  guarded (temporary g) (CResource.seqCombine (temporary y.expr) reserve)

def freshPaths (p : Control g) (y : IntegerTerm (ScopedDraft scope) b)
    (env : IntegerBindings) (test : Int) (n : Nat) :=
  paths p env test n ((y.expr.usage n).seq (exactCost 3 n))

theorem fresh_fits (run : Control.EvalIn env p test tests) (y : IntegerTerm (ScopedDraft scope) b)
    (n : Nat) : (freshPaths p y env test n).Fits ((freshWork p y).val n) ((freshSpace p y).peak.val n) := by
  have h := guarded_fits (n := n) run ((y.expr.resource_fits n).seq (exact_fits 3 n))
  apply h.relax (Nat.le_refl _)
  change _ ≤ max _ (0 + max (max _ (0 + n)) 0)
  simp only [Nat.zero_add,temporary,Nat.le_refl]


/-- Convert and scale the two sizes, compare them, reserve and release.
The two memory operations per byte apply only to the common prefix. -/
def copyWork (bytes : Nat) := 7 + 2 * bytes

def resizeWork (_p : Control g) (x : IntegerTerm (ScopedDraft scope) a)
    (y : IntegerTerm (ScopedDraft scope) b) (d : ScalarDecl) : StepCost :=
  guarded (g.resource CExpr.work)
    (CResource.seqCombine (x.expr.resource CExpr.work)
      (CResource.seqCombine (y.expr.resource CExpr.work) ⟨fun n => copyWork (offset d n)⟩))

def resizeSpace (_p : Control g) (x : IntegerTerm (ScopedDraft scope) a)
    (y : IntegerTerm (ScopedDraft scope) b) : Storage :=
  guarded (temporary g) (CResource.seqCombine (temporary x.expr)
    (CResource.seqCombine (temporary y.expr) reserve))

def resizePaths (p : Control g) (x : IntegerTerm (ScopedDraft scope) a)
    (y : IntegerTerm (ScopedDraft scope) b) (d : ScalarDecl) (oldBytes : Nat)
    (env : IntegerBindings) (test : Int) (n : Nat) :=
  paths p env test n ((x.expr.usage n).seq ((y.expr.usage n).seq
    (exactCost (copyWork (min oldBytes (offset d n))) n)))

theorem resize_fits (run : Control.EvalIn env p test tests) (x : IntegerTerm (ScopedDraft scope) a)
    (y : IntegerTerm (ScopedDraft scope) b) (d : ScalarDecl) (oldBytes n : Nat) :
    (resizePaths p x y d oldBytes env test n).Fits
      ((resizeWork p x y d).val n) ((resizeSpace p x y).peak.val n) := by
  have copies : (exactCost (copyWork (min oldBytes (offset d n))) n).Fits (copyWork (offset d n)) n :=
    (exact_fits _ _).relax (by unfold copyWork; omega) (Nat.le_refl _)
  have h := guarded_fits (n := n) run
    ((x.expr.resource_fits n).seq ((y.expr.resource_fits n).seq copies))
  apply h.relax (Nat.le_refl _)
  change _ ≤ max _ (0 + max (max _ (0 + max _ (0 + n))) 0)
  simp only [Nat.zero_add,temporary,Nat.le_refl]

theorem fresh_space (p : Control g) (y : IntegerTerm (ScopedDraft scope) b) (n : Nat) :
    (freshSpace p y).peak.val n = n ∧ (freshSpace p y).retained.val n = n := by
  change max ((g.resource CExpr.scratch).val n)
    (0 + max (max ((y.expr.resource CExpr.scratch).val n) (0 + n)) 0) = n ∧
    0 + max (0 + n) 0 = n
  rw [(g.standard n).2,(p.constant n).2,(y.expr.standard n).2,(y.scalarCost n).2.1]
  omega

theorem resize_space (p : Control g) (x : IntegerTerm (ScopedDraft scope) a)
    (y : IntegerTerm (ScopedDraft scope) b) (n : Nat) :
    (resizeSpace p x y).peak.val n = n ∧ (resizeSpace p x y).retained.val n = n := by
  change max ((g.resource CExpr.scratch).val n)
    (0 + max (max ((x.expr.resource CExpr.scratch).val n)
      (0 + max ((y.expr.resource CExpr.scratch).val n) (0 + n))) 0) = n ∧
    0 + max (0 + (0 + n)) 0 = n
  rw [(g.standard n).2,(p.constant n).2,(x.expr.standard n).2,(x.scalarCost n).2.1,
    (y.expr.standard n).2,(y.scalarCost n).2.1]
  omega

theorem fresh_constant (p : Control g) (y : IntegerTerm (ScopedDraft scope) b) (n : Nat) :
    (freshWork p y).val n = (freshWork p y).val 0 := by
  change (g.resource CExpr.work).val n + (max ((y.expr.resource CExpr.work).val n + 3) 0 + 1) =
    (g.resource CExpr.work).val 0 + (max ((y.expr.resource CExpr.work).val 0 + 3) 0 + 1)
  rw [(g.standard n).1,(p.constant n).1,(g.standard 0).1,
    (y.expr.standard n).1,(y.expr.standard 0).1,(y.scalarCost n).1]

theorem resize_work (p : Control g) (x : IntegerTerm (ScopedDraft scope) a)
    (y : IntegerTerm (ScopedDraft scope) b) (d : ScalarDecl) (n : Nat) :
    (resizeWork p x y d).val n = (resizeWork p x y d).val 0 + 2 * offset d n := by
  change (g.resource CExpr.work).val n + (max ((x.expr.resource CExpr.work).val n +
    ((y.expr.resource CExpr.work).val n + copyWork (offset d n))) 0 + 1) =
    (g.resource CExpr.work).val 0 + (max ((x.expr.resource CExpr.work).val 0 +
    ((y.expr.resource CExpr.work).val 0 + copyWork (offset d 0))) 0 + 1) + _
  rw [(g.standard n).1,(p.constant n).1,(g.standard 0).1,
    (x.expr.standard n).1,(x.expr.standard 0).1,(x.scalarCost n).1,
    (y.expr.standard n).1,(y.expr.standard 0).1,(y.scalarCost n).1]
  simp only [copyWork,offset,Nat.zero_mul]
  omega


theorem linear_cells {s : Storage} (amount : ∀ n, s.peak.val n = n) (t : StepCost) :
    SourceRequirement.memory (MemoryComplexity_poly 1) t s.peak := by
  change BigO s.peak.val (gpoly 1)
  refine ⟨1,0,fun n _ => ?_⟩
  simp only [amount,gpoly,Nat.pow_one,Nat.one_mul]
  exact Nat.le_max_left _ _

theorem resize_linear (p : Control g) (x : IntegerTerm (ScopedDraft scope) a)
    (y : IntegerTerm (ScopedDraft scope) b) (d : ScalarDecl) (m : CellCost) :
    SourceRequirement.time (TimeComplexity_poly 1) (resizeWork p x y d) m := by
  let t := resizeWork p x y d
  change BigO t.val (gpoly 1)
  refine ⟨t.val 0 + 2 * stride d,1,?_⟩
  intro n pos
  change (resizeWork p x y d).val n ≤ _
  rw [resize_work,gpoly,Nat.pow_one]
  change _ ≤ (t.val 0 + 2 * stride d) * max n 1
  rw [Nat.max_eq_left pos,Nat.add_mul, Nat.mul_assoc,offset,
    Nat.mul_comm n (stride d)]
  exact Nat.add_le_add (Nat.le_mul_of_pos_right _ pos) (Nat.le_refl _)

/-- No constant upper bound covers the full linear charge. A smaller
capacity must be justified from the admitted inputs or guard. -/
theorem not_constant {s : Storage} (amount : ∀ n, s.peak.val n = n) (t : StepCost) :
    ¬ SourceRequirement.memory MemoryComplexity_O1 t s.peak := by
  intro h
  change BigO s.peak.val g1 at h
  obtain ⟨c,N,bound⟩ := h
  have bad := bound (N+c+1) (by omega)
  rw [amount] at bad
  change N+c+1 ≤ c * 1 at bad
  omega

/-- At a smaller admitted size the same expression family still fits the
bound evaluated at the caller's capacity. -/
theorem resize_mono (p : Control g) (x : IntegerTerm (ScopedDraft scope) a)
    (y : IntegerTerm (ScopedDraft scope) b) (d : ScalarDecl) {n m : Nat} (le : n ≤ m) :
    (resizeWork p x y d).val n ≤ (resizeWork p x y d).val m := by
  rw [resize_work p x y d n,resize_work p x y d m]
  exact Nat.add_le_add_left (Nat.mul_le_mul_left _ (Nat.mul_le_mul_right _ le)) _

end LeanC.Native.Heap.Usage
