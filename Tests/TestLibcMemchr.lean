import Tests.TestLibcScan
import Tests.TestLibcBuffer

/-!
Do the reference scan, the existing source byte read and the CompCert
memory model agree on a slice? The result below relates observations in
one memory. It does not execute a Clight loop or certify a CFunc.
-/
namespace Tests.LibcMemchr
open LeanC LeanC.Contracts LeanC.Clight.IntegerModel
open Tests.LibcScan LeanC.BoundedScan

variable {n : Nat}

/-- Price the probe with the original LeanC operations. The slots hold
a byte pointer, the cursor and the original int argument. -/
abbrev slots := LibcBuffer.scope

open LeanC.Clight LeanC.Native

def needle : IntegerTerm (ScopedDraft slots) (.fixed .u8) :=
  .cast .u8 (.temp (d := .fixed .s32) ⟨2,rfl⟩)

def equalByte {addr : CExpr (ScopedDraft slots) (CPointerType CUInt8Type)}
    (_path : Heap.Pointer LibcBuffer.byte addr)
    (term : IntegerTerm (ScopedDraft slots) (.fixed .u8)) :
    CExpr (ScopedDraft slots) CInt32Type :=
  .binop CEqOp.eq (.deref addr) term.expr

def probeExpr := equalByte LibcBuffer.path needle

/-- Per-visit charge is derived from the probe and cursor model. -/
theorem charge (size : Nat) :
    (iterWork probeExpr).val size = 10 ∧ (iterCells probeExpr).val size = 0 := by
  exact ⟨rfl,rfl⟩

theorem bounds (size : Nat) :
    (scanWork probeExpr).val size ≤ 3 + size * 10 ∧ (scanCells probeExpr).val size ≤ 1 := by
  have t := forNTimeAux_le (body := fun _ => iterWork probeExpr) (K := 10)
    (fun _ m => Nat.le_of_eq (charge m).1) size size
  have m := forNMemAux_le (body := fun _ => iterCells probeExpr) (K := 0)
    (fun _ m => Nat.le_of_eq (charge m).2) size size
  exact ⟨Nat.add_le_add_left t 3, Nat.add_le_add_left m 1⟩

theorem growth : BigO (scanWork probeExpr).val (gpoly 1) ∧ BigO (scanCells probeExpr).val g1 := by
  refine ⟨⟨13,0,fun size _ => ?_⟩,BigO.const_le_one _ (K := 1) (fun size => (bounds size).2)⟩
  simp only [gpoly,Nat.pow_one]
  have := (bounds size).1
  change (scanWork probeExpr).val size ≤ 13 * max size 1
  omega

def domain (c : Int) (xs : Bytes n) :=
  InRange .s32 c ∧ InRange .u64 n ∧ ∀ i, InRange .u8 (xs i)

def endOfReads : Option (Fin n) → Nat
  | none => n
  | some i => i.val+1

def spec (n : Nat) : Contract Int (Option (Fin n)) (Bytes n) (Fin n) (List Nat) where
  requires := domain
  ensures c xs r final := final = xs ∧ Located xs c r
  modifies _ _ _ := False
  history e := e.history = List.range (endOfReads e.result) ∧ e.history.length ≤ n
  time m := 3 + m * 10
  memory _ := 1

/-- Every entry is a probe of immutable input. The history records
offsets, not volatile events. -/
def runs (n : Nat) : Behavior Int (Option (Fin n)) (Bytes n) (List Nat) := fun e =>
  domain e.input e.initial ∧ e.final = e.initial ∧
  ∃ r, Visits (matchByte e.initial e.input) 0 r e.history ∧ e.result = r.map Prod.fst

theorem holds (n : Nat) :
    Holds (spec n) (fun _ _ => False) (runs n) (scanWork probeExpr) (scanCells probeExpr) := by
  constructor
  · intro c xs ok
    exact ⟨⟨c,xs,_,xs,_⟩,⟨ok,rfl,_,complete (matchByte xs c),rfl⟩,rfl,rfl⟩
  · exact fun _ h => h.1
  · rintro e ⟨_,unchanged,r,v,eq⟩
    refine ⟨unchanged,?_⟩
    rw [eq,v.spec.1]
    exact located _ _
  · exact fun _ _ _ h => h.elim
  · rintro e ⟨_,_,r,v,eq⟩
    refine ⟨?_,v.count.2⟩
    have tr := v.spec.2.2.2.2
    rw [Nat.sub_zero,← List.range_eq_range'] at tr
    rw [tr,eq]
    cases r <;> rfl
  · exact bounds
  · intro _ h
    cases h

/-- Connect the all-sizes contract to the path of this actual input
length. In particular an empty slice incurs no probe charge. -/
theorem path_bound (e) (h : runs n e) :
    ∃ r, e.result = r.map Prod.fst ∧
      (scanUsage probeExpr (α := Unit) (n := n) r e.history).Fits
        ((spec n).time n) ((spec n).memory n) := by
  obtain ⟨_,_,r,v,eq⟩ := h
  exact ⟨r,eq,(scan_fits probeExpr v).relax (bounds n).1 (bounds n).2⟩

private theorem visits_cost (n k : Nat) : visitsUsage probeExpr n k (k * 10) 0 := by
  have one : iteration probeExpr n 10 0 := by
    simp [iteration,probeExpr,equalByte,needle,LibcBuffer.index,IntegerTerm.expr,CExpr.usage,CExpr.Usage.seq,CExpr.Usage.branch,
      CExpr.Usage.unit,CExpr.Usage.choice,CExpr.Usage.exactCost,and_assoc,
      show CExpr.shortCircuit CEqOp.eq = false from rfl]
  induction k with
  | zero => exact ⟨rfl,rfl⟩
  | succ k ih => exact ⟨_,_,_,_,ih,one,Nat.succ_mul _ _,rfl⟩

/-- A miss consumes the full budget. Neither a smaller time cap nor
zero scratch can cover all paths in this cursor model. -/
theorem miss_budget {xs : Bytes n} {c : Int} {tr : List Nat}
    (v : Visits (matchByte xs c) 0 none tr) (t m : Nat) :
    (scanUsage probeExpr (α := Unit) (n := n) none tr).Fits t m ↔
      3 + n * 10 ≤ t ∧ 1 ≤ m := by
  constructor
  · intro paid
    have len : tr.length = n := v.count.1
    exact paid.2 ⟨n*10,0,len ▸ visits_cost n tr.length,rfl,rfl⟩
  · rintro ⟨time,space⟩
    exact (scan_fits probeExpr v).relax (Nat.le_trans (bounds n).1 time)
      (Nat.le_trans (bounds n).2 space)

open LeanC.Native LeanC.Native.Heap LeanC.Native.Aggregate
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open Tests.LibcBuffer

/-- For arbitrary matching memories, a null result excludes every match.
Otherwise the result points to the first matching byte of this slice.
Every visited position admits a successful load from that same memory. -/
theorem realization {h : CHeap scalarTarget} {count : Int} {start : Nat}
    (ref : CDynamicMemoryBlock h ⟨byte,count⟩) (xs : Bytes n) (c : Int)
    (fits : start + n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i))
    {ids : Blocks} {m : mem} (world : Realizes h ids m)
    (agree : Agrees h (contents ref xs start) ids m) :
    let encode := address (n := n) (ids ref.id) start
    let found := encode (memchr xs c)
    let reads := List.range (endOfReads (memchr xs c))
    let atByte := fun i => Mem.loadv .Mint8unsigned m (encode (some i))
    let hit := fun i => atByte i = some (scalarDatum byte.kind (convertInt .u8 c))
    (∀ j ∈ reads, ∃ i : Fin n, i.val = j ∧ atByte i = some (scalarDatum byte.kind (xs i))) ∧
    ((found = Vnullptr ∧ ∀ i, ¬ hit i) ∨
      ∃ i : Fin n, found = encode (some i) ∧ found ≠ Vnullptr ∧ hit i ∧
        ∀ j : Fin n, j.val < i.val → ¬ hit j) := by
  dsimp only
  have matchAt := fun i => load_eq_iff ref xs fits range world agree i (convert_range .u8 c)
  have first := located xs c
  constructor
  · intro j hj
    have bound := List.mem_range.mp hj
    have lt : j < n := by
      cases e : memchr xs c <;> rw [e,endOfReads] at bound <;> omega
    exact ⟨⟨j,lt⟩,rfl,load ref xs fits world agree _⟩
  · cases e : memchr xs c with
    | none =>
      rw [e] at first
      exact .inl ⟨rfl,fun i eq => first i ((matchAt i).mp eq)⟩
    | some i =>
      rw [e] at first
      exact .inr ⟨i,rfl,(fun eq => by cases (address_null _ _).mp eq),
        (matchAt i).mpr first.1,fun j lt eq => first.2 j lt ((matchAt j).mp eq)⟩

/-- A fault must stop this memory observation with an explicit error.
Only a successfully loaded, unequal byte permits the next probe. -/
def observe (m : mem) (b : block) (start : Nat) (c : Int) (i : Fin n) :
    Option (Except Unit Unit) :=
  match (Mem.loadv .Mint8unsigned m (address b start (some i))).bind (readBack byte.kind) with
  | none => some (.error ())
  | some x =>
    if compareAt .equalTo .s32 x (convertInt .u8 c) = 1 then some (.ok ()) else none

/-- The memory need only agree through the last byte actually visited.
A witness for a shorter prefix suffices on early return. The mathematical
extension xs past that point need not be readable or even representable.
Visits.spec identifies the result of running scan on these loads. -/
theorem prefix_reads {h : CHeap scalarTarget} {count : Int} {start : Nat}
    (ref : CDynamicMemoryBlock h ⟨byte,count⟩) (xs : Bytes n) (c : Int)
    {r : Option (Fin n × Unit)} {tr : List Nat}
    (v : Visits (matchByte xs c) 0 r tr)
    (fits : start + tr.length ≤ count.toNat)
    (range : ∀ i : Fin tr.length, InRange .u8 (xs (i.castLE v.count.2)))
    {ids : Blocks} {m : mem} (world : Realizes h ids m)
    (agree : Agrees h (contents ref (fun i => xs (i.castLE v.count.2)) start) ids m) :
    Visits (observe m (ids ref.id) start c) 0 (r.map (Prod.map id Except.ok)) tr := by
  apply v.map
  intro i visited
  have lt : i.val < tr.length := by
    have e := v.spec.2.2.2.2
    rw [Nat.sub_zero,← List.range_eq_range'] at e
    rw [v.count.1]
    exact List.mem_range.mp (e ▸ visited)
  let j : Fin tr.length := ⟨i.val,lt⟩
  have loaded : Mem.loadv .Mint8unsigned m (address (ids ref.id) start (some i)) =
      some (scalarDatum byte.kind (xs i)) :=
    load ref _ fits world agree j
  have validByte : InRange .u8 (xs i) := range j
  unfold observe
  rw [loaded, Option.bind_some, read_back (k := byte.kind) validByte]
  have p : convertInt .s32 (xs i) = xs i := promotion_value validByte
  have q : convertInt .s32 (convertInt .u8 c) = convertInt .u8 c :=
    promotion_value (convert_range .u8 c)
  simp only [compareAt,p,q,compareValues,truthInt,matchByte]
  change (if (if decide (xs i = convertInt .u8 c) then (1 : Int) else 0) = 1 then
    some (Except.ok () : Except Unit Unit) else none) = _
  by_cases eq : xs i = convertInt .u8 c <;> simp [eq]

end Tests.LibcMemchr
