import LeanC.Native.MoveDirection
import Tests.TestMoveDirection

namespace LeanC.Native.TestMove
open LeanC.Native.Resource LeanC.Native.Heap LeanC.Clight.IntegerModel LeanC.ByteTransfer
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- The standard resource store charges two sequencing transitions and
one decision in addition to the bounded scan and one transfer. The
closed form is a bound, including on paths which find an early hit. -/
theorem native_cost :
    Transfer.moveBounds = costs ⟨fun n => 12*n+18⟩ CResource.zero CResource.zero := by
  rw [Transfer.moveBounds,Transfer.bounds_eq]
  change costs ⟨fun n => 1 + (6*n+9 + (1+(1+(n*6+6))))⟩ CResource.zero CResource.zero = _
  congr 2
  funext n
  omega

/-- The source model counts individual pointer and integer operations,
while Clight uses one transition for a complete assignment. The two
source cells hold temporaries and require no extra accessible bytes. -/
theorem source_cost (n : Nat) :
    MoveDirection.work.val n = 6 + n*25 ∧ MoveDirection.cells.val n = 2 := by
  have rate (k : Nat) : forNTimeAux k (fun _ => BoundedScan.iterWork MoveDirection.expr) n =
      k*8 := by
    induction k with
    | zero => rfl
    | succ k ih =>
      rw [forNTimeAux,ih,Nat.succ_mul]
      rfl
  have scratch := forNMemAux_le (body := fun _ => BoundedScan.iterCells MoveDirection.expr)
    (K := 0) (fun _ _ => Nat.le_refl _) n n
  have empty := Nat.eq_zero_of_le_zero scratch
  open MoveDirection BoundedScan in
    change 3 + forNTimeAux n (fun _ => iterWork MoveDirection.expr) n +
      (max ((copyWork true).val n) ((copyWork false).val n) + 1) = _ ∧
      max (1 + forNMemAux n (fun _ => iterCells MoveDirection.expr) n)
        (max ((copyCells true).val n) ((copyCells false).val n)) + 1 = _
  rw [rate,empty]
  simp only [MoveDirection.copyWork,MoveDirection.copyCells,IterationCost.work_eq,IterationCost.cells_eq]
  change 3 + n*8 + (max (2+n*17) (2+n*11) + 1) = _ ∧
    max (1+0) (max (1+if n = 0 then 0 else 0) (1+if n = 0 then 0 else 0)) + 1 = _
  simp only [ite_self]
  omega

theorem lowering_factor (n : Nat) :
    (Transfer.moveBounds.get .head : StepCost).val n ≤ 3 * MoveDirection.work.val n := by
  rw [native_cost,(source_cost n).1]
  change 12*n + 18 ≤ _
  omega

theorem linear :
    costInClass (axis := .time) StepCost (TimeComplexity_poly 1) (Transfer.moveBounds.get .head) ∧
    costInZero Storage (Transfer.moveBounds.get (.tail .head)) := by
  constructor
  · have h : BigO (Transfer.moveBounds.get .head : StepCost).val MoveDirection.work.val :=
      ⟨3,0,fun n _ => Nat.le_trans (lowering_factor n) (Nat.mul_le_mul_left _ (Nat.le_max_left _ _))⟩
    exact h.trans MoveDirection.complexity.1
  · rw [native_cost]
    rfl

open Tests.ArgumentBinding

variable {n : Nat} {xs : LibcScan.Bytes n} {start off : Nat}
    {dst src : CDynamicMemoryBlock heap request}

def inputs (ids : Blocks) (dst src : CDynamicMemoryBlock heap request)
    (start off n : Nat) : temp_env :=
  PTree.set (tempId 3) (intValue .u64 n)
    (PTree.set (tempId 0) (ptrValue LibcBuffer.byte (ids dst.id) start)
      (PTree.set (tempId 1) (ptrValue LibcBuffer.byte (ids src.id) off) (create_undef_temps [])))

variable (ge : genv) (xi : ExternalCalls) (fn : function) (k : cont) (e : env)
    {ids : Blocks} {m : mem}

def observed (ids : Blocks) (m : mem) (dst : CDynamicMemoryBlock heap request)
    (start : Nat) (src : CDynamicMemoryBlock heap request) (off n : Nat)
    (reverse : Bool) (index : Fin 3) (answer : Int) :=
  MoveDirection.choose dst start src off n = reverse ∧
  Executes standard (costs ⟨fun n => 12*n+18⟩ CResource.zero CResource.zero) n xi ge fn k e
    (inputs ids dst src start off n) m Transfer.moveCode
    (fun _ _ after => Heap.Initialized ids after dst index answer ∧ (n = 0 → after = m))

theorem check (live : Realizes heap ids m) (known : Agrees heap data ids m)
    (fits : start+n ≤ 3) (source : LibcDifference.Slice data src off xs)
    {reverse : Bool} {index : Fin 3} {answer : Int}
    (order : reverseNeeded dst start src off n = reverse)
    (value : (move dst start fits valid source).final dst.id index.val = some answer) :
    observed ge xi fn k e ids m dst start src off n reverse index answer := by
  refine ⟨MoveDirection.choose_eq.trans order,?_⟩
  have run := Transfer.runMove (ge := ge) (xi := xi) (fn := fn) (k := k) (e := e)
    (le := inputs ids dst src start off n) (dst := dst) (start := start)
    fits valid source (Tests.MoveDirection.admitted n) live known rfl rfl rfl
  rw [native_cost] at run
  apply Total.weaken run
  rintro _ _ ⟨⟨out,after,rfl,post⟩,bound⟩
  exact ⟨⟨out,after,rfl,post.2.2.2.1 dst index value,post.2.2.2.2.2⟩,bound⟩

/-- The same code and initial memory witness both overlap orders,
a different generation with a previously unknown destination byte,
a hit at zero, and an empty one-past slice. -/
theorem cases (initial : mem) :
    ∃ ids m, Realizes heap ids m ∧ Agrees heap data ids m ∧
      observed ge xi fn k e ids m original 1 original 0 2 true 1 7 ∧
      observed ge xi fn k e ids m original 0 original 1 2 false 0 3 ∧
      observed ge xi fn k e ids m other 1 original 0 2 false 2 3 ∧
      observed ge xi fn k e ids m original 0 original 0 2 false 0 7 ∧
      observed ge xi fn k e ids m original 3 original 3 0 false 2 3 := by
  obtain ⟨m,live,known⟩ := (contents_iff (Genv.to_senv ge.genv_genv) initial).mp valid
  exact ⟨frameBlock initial.nextblock,m,live,known,
    check _ _ _ _ _ live known (by decide) frontSlice rfl rfl,
    check _ _ _ _ _ live known (by decide) backSlice rfl rfl,
    check _ _ _ _ _ live known (by decide) frontSlice rfl rfl,
    check _ _ _ _ _ live known (by decide) frontSlice rfl rfl,
    check _ _ _ _ _ live known (by decide) emptySlice rfl rfl⟩

end LeanC.Native.TestMove
