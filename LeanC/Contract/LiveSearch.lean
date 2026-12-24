import LeanC.ByteScan

/-! The bounded search probe in an arbitrary live heap. Only its reads
of the selected slice matter. The traversal contract, cursor, expression,
admission and first-hit proof are shared with LibcLoop. -/
namespace LeanC.LiveSearch

open LeanC.Contracts LeanC.BoundedScan LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.Native LeanC.Native.Heap LeanC.LibcBuffer LeanC.LibcMemchr LeanC.LibcScan

variable {n start : Nat} {h : CHeap scalarTarget} {count c : Int}
    {ref : CDynamicMemoryBlock h ⟨byte,count⟩}
    {w : Contents} {xs : Bytes n} {ctx : ScopedDraft slots}

/-- Both operands use the current cursor and the same bindings. No
snapshot bytes are parameters of the operation. -/
def body (w : Contents) (ref : CDynamicMemoryBlock h ⟨byte,count⟩)
    (start : Nat) : Probes n Int Unit := fun r =>
  r.final = r.initial ∧
  ∃ j t x y, Pointer.EvalIn (LibcLoop.env r.initial r.input) count.toNat start path j t ∧
    read? w ref j = some x ∧ needle.Evaluates (LibcLoop.env r.initial r.input) y ∧
    r.result = if compareAt .equalTo .s32 x y = 1 then some () else none

abbrev runs (w : Contents) (ref : CDynamicMemoryBlock h ⟨byte,count⟩)
    (start : Nat) (xs : Bytes n) : Traversals n Int Unit :=
  traversals (LibcLoop.inv xs) (body w ref start)

/-- Pointer evaluation determines a unique in-slice address. All bytes
outside this slice, including those in other generations, are irrelevant. -/
theorem read_eq (s : LibcDifference.Slice w ref start xs) {i : Fin n} {j t : Nat}
    (p : Pointer.EvalIn (LibcLoop.env c i) count.toNat start path j t) :
    j = start+i.val ∧ t = 0 ∧ read? w ref j = some (xs i) := by
  have bound := s.bound
  have fits := s.1
  have ix : InRange .u64 i.val := by
    change 0 ≤ (i.val : Int) ∧ (i.val : Int) < 18446744073709551616
    omega
  have addr : Pointer.EvalIn (LibcLoop.env c i) count.toNat start path (start+i.val) 0 :=
    .add (.var (by omega)) (.integer (.temp _ rfl ix)) (by omega) (by omega)
  obtain ⟨rfl,rfl⟩ := p.unique addr
  exact ⟨rfl,rfl,read_some.mpr ⟨⟨_,by omega⟩,rfl,s.2 i⟩⟩

theorem body_iff (s : LibcDifference.Slice w ref start xs)
    (r : Run (Fin n) (Option Unit) Int Unit) (ok : domain r.initial xs) :
    body w ref start r ↔ LibcLoop.body ref xs start r := by
  have agree : ∀ {j t}, Pointer.EvalIn (LibcLoop.env r.initial r.input) count.toNat start path j t →
      read? w ref j = read? (contents ref xs start) ref j := by
    intro j t p
    exact (read_eq s p).2.2.trans (read_eq ⟨s.1,known ref xs start⟩ p).2.2.symm
  constructor
  · rintro ⟨same,j,t,x,y,p,load,arg,answer⟩
    exact ⟨ok,same,x,y,⟨j,t,p,(agree p).symm.trans load,arg⟩,answer⟩
  · rintro ⟨_,same,x,y,⟨j,t,p,load,arg⟩,answer⟩
    exact ⟨same,j,t,x,y,p,(agree p).trans load,arg,answer⟩

/-- Equivalence holds for every permitted run, including its whole
observed history. There is no premise on unvisited probe results. -/
theorem runs_eq (s : LibcDifference.Slice w ref start xs) :
    runs w ref start xs = traversals (LibcLoop.inv xs) (LibcLoop.body ref xs start) := by
  funext r
  apply propext
  constructor
  · rintro ⟨ok,same,q,v,actual⟩
    exact ⟨ok,same,q,v,fun i seen => (body_iff s ⟨i,r.initial,q i,r.initial,()⟩ ok).mp (actual i seen)⟩
  · rintro ⟨ok,same,q,v,actual⟩
    exact ⟨ok,same,q,v,fun i seen => (body_iff s ⟨i,r.initial,q i,r.initial,()⟩ ok).mpr (actual i seen)⟩

theorem checked (s : LibcDifference.Slice w ref start xs) (paid : Admitted ctx probeExpr n) :
    CContext.Satisfies ctx (traversalSpec probeExpr (LibcLoop.inv xs) (matchByte xs))
      (fun _ _ => False) (runs w ref start xs)
      (scanWork probeExpr) (scanCells probeExpr) (charges probeExpr n) := by
  rw [runs_eq s]
  exact LibcLoop.checked ref xs s.1 paid

variable {r : Run Unit (Option (Fin n × Unit)) Int (List Nat)}

/-- The actual run supplies the visit evidence used for path costs. -/
theorem visits (s : LibcDifference.Slice w ref start xs) (run : runs w ref start xs r) :
    Visits (matchByte xs r.initial) 0 r.result r.history := by
  rw [runs_eq s] at run
  exact (LibcLoop.reference ref xs s.1 run).2.2

/-- The exact return and the sequence of relative offsets actually read. -/
theorem observe (s : LibcDifference.Slice w ref start xs) (run : runs w ref start xs r) :
    r.result.map Prod.fst = memchr xs r.initial ∧
    r.history = List.range (endOfReads (memchr xs r.initial)) := by
  rw [runs_eq s] at run
  obtain ⟨behavior,answer,_⟩ := LibcLoop.reference ref xs s.1 run
  rw [← answer]
  exact ⟨rfl,((holds n).history _ behavior).1⟩

/-- Every visited cursor corresponds to a successful source read on
the supplied allocation and to the needle conversion in that same probe. -/
theorem prefixReads (s : LibcDifference.Slice w ref start xs) (run : runs w ref start xs r)
    {j : Nat} (seen : j ∈ r.history) :
    ∃ i : Fin n, i.val = j ∧
      Pointer.EvalIn (LibcLoop.env r.initial i) count.toNat start path (start+j) 0 ∧
      read? w ref (start+j : Nat) = some (xs i) ∧
      needle.Evaluates (LibcLoop.env r.initial i) (convertInt .u8 r.initial) := by
  obtain ⟨ok,_,q,v,actual⟩ := run
  have lt : j < n := by
    rw [v.spec.2.2.2.2,Nat.sub_zero,← List.range_eq_range'] at seen
    exact Nat.lt_of_lt_of_le (List.mem_range.mp seen) v.spec.2.2.2.1
  let i : Fin n := ⟨j,lt⟩
  obtain ⟨_,_,_,_,_,p,_,_,_⟩ := actual i seen
  obtain ⟨rfl,rfl,load⟩ := read_eq s p
  exact ⟨i,rfl,p,load,.cast .u8 (.temp _ rfl ok.1)⟩

/-- Derive an actual run from admission at the supplied length. -/
theorem execute (ok : ValidContents h w) (s : LibcDifference.Slice w ref start xs)
    (arg : InRange .s32 c) (paid : Admitted ctx probeExpr n) :
    runs w ref start xs
      ⟨(),c,scan (matchByte xs c) 0,c,List.range (endOfReads (memchr xs c))⟩ := by
  obtain ⟨⟨⟨⟩,x,result,y,hist⟩,run,_,rfl⟩ :=
    (checked s paid).toHolds.covers () c ⟨arg,s.length,s.range ok⟩
  have answer : hist = List.range (endOfReads (memchr xs x)) := (observe s run).2
  have eq : result = scan (matchByte xs x) 0 := (visits s run).spec.1
  have same : y = x := run.2.1
  subst y hist result
  exact run

end LeanC.LiveSearch
