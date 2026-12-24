import LeanC.Contract.RecordExecution

/-! Argument setup for a record consumer in one scope. On a hit the
search cursor becomes the cut, then the transfer cursor becomes the
result. The clear reuses the former search cursor only after the cut
has been copied into its count slot. -/
namespace LeanC.RecordSetup
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Heap
open LeanC.LibcBuffer (byte)
open LeanC.ConsumeRecord (remaining partition)
open LeanC.CResource

abbrev scope :=
  [CPointerType CUInt8Type,CUInt64Type,CInt32Type,CUInt64Type,CPointerType CUInt8Type,CUInt64Type]
abbrev Root := CVarRef (ScopedDraft scope) (CPointerType CUInt8Type)
abbrev Word := IntegerTerm (ScopedDraft scope) (.fixed .u64)
abbrev Signed := IntegerTerm (ScopedDraft scope) (.fixed .s32)

def root : Root := ⟨0,rfl⟩
def cursor : Word := .temp ⟨1,rfl⟩
def needle : Signed := .temp ⟨2,rfl⟩
def count : Word := .temp ⟨3,rfl⟩
def suffixPtr : Root := ⟨4,rfl⟩
def result : Word := .temp ⟨5,rfl⟩

def cut : Word := .ring .sumOp .u64 rfl cursor (.literal .u64 1 (by decide))
def keep : Word := .ring .differenceOp .u64 rfl count cursor
def suffixPath := (Pointer.var (d := byte) root).add (.integer cursor)
def clearPath := (Pointer.var (d := byte) root).add (.integer count)
def clearValue : Signed := .literal .s32 0 (by decide)

variable {n start : Nat} {h : CHeap scalarTarget} {size : Int}

/-- Project just the integer slots read by the preparations. -/
def bindings (i : Fin n) : IntegerBindings := fun j =>
  if j = 1 then some (.u64,i.val) else if j = 3 then some (.u64,n) else none

def afterCut (i : Fin n) : IntegerBindings := fun j =>
  if j = 1 then some (.u64,(i.val+1 : Nat)) else bindings i j

def afterKeep (i : Fin n) : IntegerBindings := fun j =>
  if j = 3 then some (.u64,remaining i) else afterCut i j

def moving (i : Fin n) (k : Nat) : IntegerBindings := fun j =>
  if j = 5 then some (.u64,k) else afterKeep i j

def afterMove (i : Fin n) := moving i (remaining i)

def clearing (i : Fin n) (k : Nat) : IntegerBindings := fun j =>
  if j = 1 then some (.u64,k) else if j = 2 then some (.s32,0)
  else if j = 3 then some (.u64,(i.val+1 : Nat)) else afterMove i j

def exhausted (n : Nat) : IntegerBindings := fun j =>
  if j = 1 ∨ j = 3 then some (.u64,n) else none

private theorem range (x : Nat) (bound : x ≤ 18446744073709551615) : InRange .u64 x := by
  change 0 ≤ (x : Int) ∧ (x : Int) < 18446744073709551616
  omega

theorem cut_eval (bound : n ≤ 18446744073709551615) (i : Fin n) :
    cut.Evaluates (bindings i) (i.val+1 : Nat) := by
  have a := range i.val (by omega)
  refine .ring _ rfl (.temp _ rfl a) (.literal _ _ _) ?_
  rw [ringAt,convert_preserves a,convert_preserves (by decide : InRange .u64 1)]
  change some (convertInt .u64 (↑(i.val+1) : Int)) = _
  rw [convert_preserves (range (i.val+1) (by omega))]

theorem keep_eval (bound : n ≤ 18446744073709551615) (i : Fin n) :
    keep.Evaluates (afterCut i) (remaining i) := by
  have a := range n bound
  have b := range (i.val+1) (by omega)
  refine .ring _ rfl (.temp _ rfl a) (.temp _ rfl b) ?_
  rw [ringAt,convert_preserves a,convert_preserves b]
  change some (convertInt .u64 ((n : Int) - ↑(i.val+1))) = _
  rw [← Int.ofNat_sub i.isLt,convert_preserves (range _ (by omega))]
  rfl

/-- The suffix may begin one past the allocation if its length is
zero. Neither pointer addition by itself implies a valid load. -/
theorem suffix_eval (ref : CDynamicMemoryBlock h ⟨byte,size⟩)
    (fits : start+n ≤ size.toNat) (i : Fin n) :
    Pointer.EvalIn (afterCut i) size.toNat start suffixPath (start+(i.val+1)) 0 := by
  have := LibcLimits.extent_bound ref fits
  exact .add (.var (by omega)) (.integer (.temp _ rfl (range (i.val+1) (by omega))))
    (by omega) (by omega)

theorem clear_eval (ref : CDynamicMemoryBlock h ⟨byte,size⟩)
    (fits : start+n ≤ size.toNat) (i : Fin n) :
    Pointer.EvalIn (afterMove i) size.toNat start clearPath (start+remaining i) 0 := by
  have := LibcLimits.extent_bound ref fits
  have := partition i
  exact .add (.var (by omega)) (.integer (.temp _ rfl (range (remaining i) (by omega))))
    (by omega) (by omega)

theorem move_args (bound : n ≤ 18446744073709551615) (i : Fin n) (k : Nat)
    (le : k ≤ remaining i) :
    cursor.Evaluates (moving i k) (i.val+1 : Nat) ∧
    count.Evaluates (moving i k) (remaining i) ∧ result.Evaluates (moving i k) k := by
  have := partition i
  exact ⟨.temp _ rfl (range _ (by omega)),.temp _ rfl (range _ (by omega)),
    .temp _ rfl (range k (by omega))⟩

theorem clear_args (bound : n ≤ 18446744073709551615) (i : Fin n) :
    cursor.Evaluates (afterMove i) (i.val+1 : Nat) ∧
    clearValue.Evaluates (afterMove i) 0 ∧
    ∀ k ≤ i.val+1, count.Evaluates (clearing i k) (i.val+1 : Nat) ∧
      needle.Evaluates (clearing i k) 0 ∧ cursor.Evaluates (clearing i k) k ∧
      result.Evaluates (clearing i k) (remaining i) := by
  have := partition i
  have len := range (i.val+1) (by omega)
  exact ⟨.temp _ rfl len,.literal _ _ _,fun k _ =>
    ⟨.temp _ rfl len,.temp _ rfl (by decide),.temp _ rfl (range k (by omega)),
      .temp _ rfl (range _ (by omega))⟩⟩

theorem miss_eval (bound : n ≤ 18446744073709551615) :
    count.Evaluates (exhausted n) n :=
  .temp _ rfl (range n bound)

/-! Each assignment has operands of the same type. Substitute the
ordinary operation costs, path usage or an extension's prices into
the same two setup sequences and the single miss assignment. -/

abbrev Assign (R : Type) := {α : Type} → [IsCType α] →
  CExpr (ScopedDraft scope) α → CExpr (ScopedDraft scope) α → R

def address {p : CExpr (ScopedDraft scope) (CPointerType CUInt8Type)}
    (_ : Pointer byte p) := p

variable {R : Type}

def beforeMove (seq : R → R → R) (assign : Assign R) : R :=
  seq (assign cursor.expr cut.expr)
    (seq (assign (.var suffixPtr) (address suffixPath)) (assign count.expr keep.expr))

def beforeClear (seq : R → R → R) (assign : Assign R) : R :=
  seq (assign (.var root) (address clearPath))
    (seq (assign count.expr cursor.expr) (assign needle.expr clearValue.expr))

def onMiss (assign : Assign R) : R := assign result.expr count.expr

variable [CResourceType R] [CResource R]

def onHit (assign : Assign R) (move clear : R) : R :=
  seqCombine (beforeMove seqCombine assign)
    (seqCombine move (seqCombine (beforeClear seqCombine assign) clear))

def price (assign : Assign R) (search move clear : R) : R :=
  seqCombine search (branchCombine (onHit assign move clear) (onMiss assign))

/-- The two transfer lengths sum to the input length. The joint work
bound from RecordCost.writes_bound uses the larger per-byte rate and
retains the fixed cost of both loops. -/
def work : StepCost :=
  price (fun lhs rhs => IterationCost.bodyWork lhs rhs)
    (BoundedScan.scanWork LibcMemchr.probeExpr) RecordCost.moveWork
    ⟨fun _ => RecordCost.clearWork.val 0⟩

/-- Add the suffix pointer and result slots to RecordCost's saved
cut and loop scratch. This upper bound permits slot reuse. -/
def cells : CellCost :=
  let peak := price (fun lhs rhs => IterationCost.bodyCells lhs rhs)
    (BoundedScan.scanCells LibcMemchr.probeExpr) RecordCost.moveCells RecordCost.clearCells
  ⟨fun k => peak.val k + 3⟩

theorem overhead (k : Nat) :
    work.val k = RecordCost.work.val k + 24 ∧ cells.val k = RecordCost.cells.val k + 2 := by
  constructor
  · change (BoundedScan.scanWork LibcMemchr.probeExpr).val k +
      (max (14 + (RecordCost.moveWork.val k + (10 + RecordCost.clearWork.val 0))) 3 + 1) =
      (BoundedScan.scanWork LibcMemchr.probeExpr).val k +
      (max (RecordCost.moveWork.val k + RecordCost.clearWork.val 0) 0 + 1) + 24
    omega
  · change max ((BoundedScan.scanCells LibcMemchr.probeExpr).val k)
      (max (max 0 (max (RecordCost.moveCells.val k) (max 0 (RecordCost.clearCells.val k)))) 0) + 3 =
      max ((BoundedScan.scanCells LibcMemchr.probeExpr).val k)
      (max (max (RecordCost.moveCells.val k) (RecordCost.clearCells.val k)) 0) + 1 + 2
    omega

theorem bound (k : Nat) : work.val k ≤ 32 + k * 21 ∧ cells.val k ≤ 4 := by
  rw [(overhead k).1,(overhead k).2]
  have := RecordCost.bound k
  omega

theorem complexity : SourceRequirement.complexity (TimeComplexity_poly 1)
    MemoryComplexity_O1 work cells := by
  refine ⟨⟨53,0,fun k _ => ?_⟩,BigO.const_le_one _ (K := 4) (fun k => (bound k).2)⟩
  change work.val k ≤ 53 * max (k ^ 1) 1
  rw [Nat.pow_one]
  have := (bound k).1
  omega

open LeanC.CExpr (Usage)

private def assignment (n : Nat) : Assign Usage :=
  fun lhs rhs => lhs.assignment rhs n

def selected (found : Option (Fin n)) : Usage :=
  match found with
  | none => onMiss (assignment n)
  | some i =>
    (beforeMove Usage.seq (assignment n)).seq
      ((IterationCost.usage (ByteOffset.dst false) (ByteOffset.src false) (remaining i)).seq
        ((beforeClear Usage.seq (assignment n)).seq
          (IterationCost.usage ByteTransfer.fillDst LibcMemchr.needle.expr (i.val+1))))

theorem setup_fits (k : Nat) :
    (beforeMove Usage.seq (assignment k)).Fits 14 0 ∧
    (beforeClear Usage.seq (assignment k)).Fits 10 0 ∧
    (onMiss (assignment k)).Fits 3 0 :=
  ⟨(cursor.expr.assignment_fits cut.expr k).seq
      (((CExpr.var suffixPtr).assignment_fits (address suffixPath) k).seq
        (count.expr.assignment_fits keep.expr k)),
    ((CExpr.var root).assignment_fits (address clearPath) k).seq
      ((count.expr.assignment_fits cursor.expr k).seq
        (needle.expr.assignment_fits clearValue.expr k)),
    result.expr.assignment_fits count.expr k⟩

theorem selected_fits (found : Option (Fin n)) :
    (selected found).Fits (RecordCost.writesWork.val n + 24) (RecordCost.writesCells.val n) := by
  obtain ⟨a,b,c⟩ := setup_fits n
  cases found with
  | none => exact c.relax (by omega) (Nat.zero_le _)
  | some i =>
    have h := RecordCost.writes_bound (Nat.le_of_eq (partition i))
    apply (a.seq ((IterationCost.usage_fits _ _ _).seq
      (b.seq (IterationCost.usage_fits _ _ _)))).relax
    · change 14 + (RecordCost.moveWork.val (remaining i) +
        (10 + RecordCost.clearWork.val (i.val+1))) ≤ _
      omega
    · change max 0 (max (RecordCost.moveCells.val (remaining i))
        (max 0 (RecordCost.clearCells.val (i.val+1)))) ≤ _
      omega

def usage (r : Option (Fin n × Unit)) (tr : List Nat) : Usage := fun t m =>
  ∃ scratch, ((BoundedScan.scanUsage LibcMemchr.probeExpr r tr).seq
    (Usage.unit.seq (selected (r.map Prod.fst)))) t scratch ∧ m = scratch+3

theorem usage_fits {p : Fin n → Option Unit} {r : Option (Fin n × Unit)} {tr : List Nat}
    (v : BoundedScan.Visits p 0 r tr) : (usage r tr).Fits (work.val n) (cells.val n) := by
  have h := (BoundedScan.scan_fits LibcMemchr.probeExpr v).seq
    ((Usage.exact_fits 1 0).seq (selected_fits (r.map Prod.fst)))
  obtain ⟨t,m,run⟩ := h.1
  refine ⟨⟨t,m+3,m,run,rfl⟩,?_⟩
  rintro _ _ ⟨_,path,rfl⟩
  obtain ⟨tw,mc⟩ := h.2 path
  rw [(overhead n).1,(overhead n).2]
  change _ ≤ (BoundedScan.scanWork LibcMemchr.probeExpr).val n +
    (max (RecordCost.writesWork.val n) 0 + 1) + 24 ∧
    _ ≤ max ((BoundedScan.scanCells LibcMemchr.probeExpr).val n)
      (max (RecordCost.writesCells.val n) 0) + 1 + 2
  omega

/-- Instantiate the preparation bound with the actual search prefix and
the same transfer lengths as the source execution. -/
theorem costs {ref : CDynamicMemoryBlock h ⟨byte,size⟩} {xs : LibcScan.Bytes n}
    {r : Contracts.Run Int Nat Contents ConsumeRecord.History} (run : ConsumeRecord.runs ref start xs r) :
    (usage (BoundedScan.scan (LibcScan.matchByte xs r.input) 0) r.history.1).Fits
      (work.val n) (cells.val n) := by
  obtain ⟨pre,found,search,_⟩ := run
  have v := LiveSearch.visits pre.2.1 search
  have eq : found = BoundedScan.scan (LibcScan.matchByte xs r.input) 0 := v.spec.1
  subst found
  exact usage_fits v

/-- Extension models may distinguish the same slot in different scopes.
The assignments here are priced in the six-slot scope. -/
def assignmentCharge (prices : SourceCharges R) : Assign R :=
  fun lhs rhs => lhs.operationCharges (storeRhs rhs) prices

def assignmentPath (law : SourceLaw R) (prices : SourceCharges R) : Assign (CExpr.Paths law) :=
  fun lhs rhs => CExpr.operationPaths law prices lhs (storeRhs rhs)

theorem setup_paths (law : SourceLaw R) (prices : SourceCharges R) :
    (beforeMove seqCombine (assignmentPath law prices)).Fits
      (beforeMove seqCombine (assignmentCharge prices)) ∧
    (beforeClear seqCombine (assignmentPath law prices)).Fits
      (beforeClear seqCombine (assignmentCharge prices)) ∧
    (onMiss (assignmentPath law prices)).Fits (onMiss (assignmentCharge prices)) := by
  unfold beforeMove beforeClear onMiss assignmentPath assignmentCharge
  refine ⟨?_,?_,CExpr.operationPaths_fits law prices⟩
  all_goals
    exact (CExpr.operationPaths_fits law prices).seq
      ((CExpr.operationPaths_fits law prices).seq (CExpr.operationPaths_fits law prices))

open LeanC.Contracts

/-- These charges keep each operation in its own source scope. In
particular, variableAt for the copy uses ByteOffset.scope. A model
pricing concrete lowered slots requires a separate correspondence. -/
def charges (found : Option (Fin n)) : SourceCosts := fun prices =>
  let search := BoundedScan.charges LibcMemchr.probeExpr n prices
  let assign := @assignmentCharge _ _ _ prices
  match found with
  | none => seqCombine search (branchCombine zero (onMiss assign))
  | some i => price assign search
      (IterationCost.charges (ByteOffset.dst false) (ByteOffset.src false) (remaining i) prices)
      (IterationCost.charges ByteTransfer.fillDst LibcMemchr.needle.expr (i.val+1) prices)

/-- Rescoping retains the original context's cost and extension
requirements. It does not rename variable prices. -/
def setupContext (ctx : ScopedDraft LibcBuffer.scope) : ScopedDraft scope := {ctx with}

def allowed (ctx : ScopedDraft LibcBuffer.scope) : Assign Prop :=
  fun lhs rhs => CExpr.ResourceProof (setupContext ctx) lhs (storeRhs rhs)

structure Admitted (ctx : ScopedDraft LibcBuffer.scope) (n : Nat) : Prop where
  loops : ConsumeRecord.Admitted ctx n
  moveSetup : 0 < n → beforeMove And (allowed ctx)
  clearSetup : 0 < n → beforeClear And (allowed ctx)
  miss : onMiss (allowed ctx)
  accepted : ctx.requiresCost work cells
  additional : ∀ found : Option (Fin n), ctx.requiresResources (charges found)

def spec (ref : CDynamicMemoryBlock h ⟨byte,size⟩) (start : Nat) (xs : LibcScan.Bytes n) :=
  { ConsumeRecord.spec ref start xs with time := work.val, memory := cells.val }

variable {ctx : ScopedDraft LibcBuffer.scope}

theorem holds (paid : Admitted ctx n) (ref : CDynamicMemoryBlock h ⟨byte,size⟩)
    (start : Nat) (xs : LibcScan.Bytes n) :
    Holds (spec ref start xs) ConsumeRecord.writes (ConsumeRecord.runs ref start xs) work cells := by
  have h := ConsumeRecord.holds paid.loops ref start xs
  exact ⟨h.covers,h.allowed,h.ensures,h.modifies,h.history,
    fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,h.extensions⟩

def setupPaths (law : SourceLaw R) (prices : SourceCharges R) :
    Option (Fin n) → CExpr.Paths law
  | none => onMiss (assignmentPath law prices)
  | some i => onHit (assignmentPath law prices)
      (IterationCost.paths (ByteOffset.dst false) (ByteOffset.src false) (remaining i) law prices)
      (IterationCost.paths ByteTransfer.fillDst LibcMemchr.needle.expr (i.val+1) law prices)

/-- Interpret the selected search and the actual cut in their original
source scopes. The two setup sequences interleave with the loop paths. -/
theorem Admitted.paths {prices : SourceCharges R} {law : SourceLaw R} {limit : R}
    {ref : CDynamicMemoryBlock h ⟨byte,size⟩} {xs : LibcScan.Bytes n}
    (paid : Admitted (ctx.limiting prices law limit) n)
    {r} (run : ConsumeRecord.runs ref start xs r) (visits : Nat → R)
    (actual : ∀ j ∈ r.history.1,
      (CExpr.operationPaths law prices LibcMemchr.probeExpr none).has (visits j))
    {branch : R} (path : (setupPaths law prices (LibcScan.memchr xs r.input)).has branch) :
    law.covers (seqCombine
      (seqCombine (prices.store CUInt64Type)
        (BoundedScan.selected law prices visits (LibcScan.memchr xs r.input).isSome r.history.1))
      (law.selected branch)) limit := by
  obtain ⟨pre,found,search,_⟩ := run
  have v := LiveSearch.visits pre.2.1 search
  have answer : found.map Prod.fst = LibcScan.memchr xs r.input :=
    (LiveSearch.observe pre.2.1 search).1
  have hit : (LibcScan.memchr xs r.input).isSome = found.isSome := by
    rw [← answer]; cases found <;> rfl
  apply law.trans _ (paid.additional (LibcScan.memchr xs r.input)).2
  rw [hit]
  have scan := law.seq (law.refl (prices.store CUInt64Type))
    (v.covered LibcMemchr.probeExpr law prices visits actual)
  obtain ⟨left,right,miss⟩ := setup_paths law prices
  cases choice : LibcScan.memchr xs r.input <;> rw [choice] at path
  · exact law.seq scan (law.no _ (miss.2 _ path))
  · exact law.seq scan (law.yes _ ((left.seq ((IterationCost.paths_fit _ _ _ _ _).seq
      (right.seq (IterationCost.paths_fit _ _ _ _ _)))).2 _ path))

end LeanC.RecordSetup
