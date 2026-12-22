import LeanC.Contract.BoundedScan
import LeanC.PointerConstruction

/-! Source operands, byte slices and reference answers for bounded scans.
The two probes use the same cursor and traversal semantics. -/
namespace LeanC.LibcScan
open LeanC LeanC.Clight.IntegerModel

open LeanC.BoundedScan
variable {n : Nat}

abbrev Bytes (n : Nat) := Fin n → Int

def matchByte (xs : Bytes n) (c : Int) (i : Fin n) : Option Unit :=
  if xs i = convertInt .u8 c then some () else none

def memchr (xs : Bytes n) (c : Int) := (scan (matchByte xs c) 0).map Prod.fst

def Located (xs : Bytes n) (c : Int) : Option (Fin n) → Prop
  | none => ∀ j, xs j ≠ convertInt .u8 c
  | some i => xs i = convertInt .u8 c ∧ ∀ j : Fin n, j.val < i.val → xs j ≠ convertInt .u8 c

theorem located (xs : Bytes n) (c : Int) : Located xs c (memchr xs c) := by
  have h := (complete (matchByte xs c)).spec.2.1
  unfold memchr
  cases e : scan (matchByte xs c) 0 with
  | none => simpa [e,First,matchByte,Located] using h
  | some p =>
    obtain ⟨i,⟨⟩⟩ := p
    simpa [e,First,matchByte,Located] using h

/-- Both bytes are consumed by the same probe that supplies the
difference. There is no second load at the first mismatch. -/
def difference (xs ys : Bytes n) (i : Fin n) : Option Int :=
  let d := xs i - ys i
  if d = 0 then none else some d

def memcmp (xs ys : Bytes n) := ((scan (difference xs ys) 0).map Prod.snd).getD 0

theorem compared (xs ys : Bytes n) (hx : ∀ i, InRange .u8 (xs i))
    (hy : ∀ i, InRange .u8 (ys i)) :
    InRange .s32 (memcmp xs ys) ∧
    ((memcmp xs ys = 0 ∧ ∀ i, xs i = ys i) ∨
      ∃ i : Fin n, (∀ j : Fin n, j.val < i.val → xs j = ys j) ∧
        xs i ≠ ys i ∧ memcmp xs ys = xs i - ys i) := by
  have h := (complete (difference xs ys)).spec.2.1
  unfold memcmp
  cases e : scan (difference xs ys) 0 with
  | none =>
    refine ⟨by change InRange .s32 0; decide, .inl ⟨rfl,?_⟩⟩
    simpa [e,First,difference,Int.sub_eq_zero] using h
  | some p =>
    obtain ⟨i,d⟩ := p
    rw [e] at h
    obtain ⟨_,diff,before⟩ := h
    simp [difference,Int.sub_eq_zero] at diff before
    obtain ⟨ne,rfl⟩ := diff
    refine ⟨?_, .inr ⟨i,before,ne,rfl⟩⟩
    have a := hx i
    have b := hy i
    change 0 ≤ xs i ∧ xs i < 256 at a
    change 0 ≤ ys i ∧ ys i < 256 at b
    change -2147483648 ≤ xs i - ys i ∧ xs i - ys i < 2147483648
    omega


end LeanC.LibcScan

namespace LeanC.LibcBuffer

open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open LeanC.Native.Heap LeanC.Native.Aggregate

abbrev byte := ScalarDecl.integer (.fixed .u8)

variable {h : CHeap scalarTarget} {count : Int} {n start : Nat}
    (ref : CDynamicMemoryBlock h ⟨byte, count⟩) (xs : Fin n → Int)

/-- Only the slice is known. A prefix or suffix of the same allocation
may still be uninitialized. -/
def contents (start : Nat) : Contents := fun id j =>
  if inside : id = ref.id ∧ start ≤ j ∧ j - start < n then
    some (xs ⟨j - start, inside.2.2⟩)
  else none

theorem known (start : Nat) (i : Fin n) :
    contents ref xs start ref.id (start + i.val) = some (xs i) := by
  simp [contents, i.isLt]

theorem valid (start : Nat) (range : ∀ i, InRange .u8 (xs i)) :
    ValidContents h (contents ref xs start) := by
  intro d k other j z entry
  unfold contents at entry
  split at entry
  · rename_i inside
    have live := other.live
    rw [inside.1, ref.live] at live
    cases live
    cases entry
    exact range _
  · contradiction

def input (fits : start + n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i))
    (i : Fin n) : Heap.Input byte where
  heap := h
  count := count
  ref := ref
  contents := contents ref xs start
  index := ↑(start + i.val)
  value := xs i
  read := read_some.mpr ⟨⟨start + i.val, by omega⟩, rfl, known ref xs start i⟩
  range := range i

variable (fits : start + n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i))

abbrev scope := [CPointerType byte.type, CUInt64Type, CInt32Type]
def bindings (i : Fin n) : IntegerBindings := fun j =>
  if j = 1 then some (.u64, i.val) else none

def base : CVarRef (ScopedDraft scope) (CPointerType byte.type) := ⟨0,rfl⟩
def index : IntegerTerm (ScopedDraft scope) (.fixed .u64) := .temp ⟨1,rfl⟩
def path := (Pointer.var (d := byte) base).add (.integer index)

end LeanC.LibcBuffer

namespace LeanC.LibcMemchr
open LeanC LeanC.Contracts LeanC.Clight.IntegerModel
open LeanC.LibcScan LeanC.BoundedScan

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

end LeanC.LibcMemchr

namespace LeanC.LibcLoop
open LeanC LeanC.Contracts LeanC.BoundedScan LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.Native LeanC.Native.Heap
open LeanC.LibcBuffer LeanC.LibcMemchr LeanC.LibcScan

variable {n start : Nat} {h : CHeap scalarTarget} {count : Int}
    (ref : CDynamicMemoryBlock h ⟨byte,count⟩) (xs : Bytes n)

def env (c : Int) (i : Fin n) : IntegerBindings := fun j =>
  if j = 2 then some (.s32,c) else bindings i j

/-- The cursor and needle share an environment. The pointer is the
root at slot zero of the single live allocation being inspected. -/
def operands (start : Nat) (i : Fin n) (c x y : Int) :=
  ∃ j t, Pointer.EvalIn (env c i) count.toNat start path j t ∧
    read? (contents ref xs start) ref j = some x ∧ needle.Evaluates (env c i) y

theorem operands_iff (fits : start + n ≤ count.toNat) (i : Fin n)
    {c x y : Int} (ok : domain c xs) :
    operands ref xs start i c x y ↔ x = xs i ∧ y = convertInt .u8 c := by
  have pos : InRange .u64 i.val := by
    have bound := ok.2.1
    change 0 ≤ (n : Int) ∧ (n : Int) < 18446744073709551616 at bound
    change 0 ≤ (i.val : Int) ∧ (i.val : Int) < 18446744073709551616
    omega
  have ptr : Pointer.EvalIn (env c i) count.toNat start path (start+i.val) 0 :=
    .add (.var (by omega)) (.integer (.temp _ rfl pos)) (by omega) (by omega)
  have loadAt : read? (contents ref xs start) ref (start+i.val : Nat) = some (xs i) :=
    (input ref xs fits ok.2.2 i).read
  have arg : needle.Evaluates (env c i) (convertInt .u8 c) :=
    .cast .u8 (.temp _ rfl ok.1)
  constructor
  · rintro ⟨j,t,p,xval,yval⟩
    rw [(p.unique ptr).1] at xval
    exact ⟨Option.some.inj (xval.symm.trans loadAt), Option.some.inj (yval.correct.symm.trans arg.correct)⟩
  · rintro ⟨rfl,rfl⟩
    exact ⟨_,_,ptr,loadAt,arg⟩

def body (start : Nat) : Probes n Int Unit := fun r =>
  domain r.initial xs ∧ r.final = r.initial ∧
  ∃ x y, operands ref xs start r.input r.initial x y ∧
    r.result = if compareAt .equalTo .s32 x y = 1 then some () else none

def inv (xs : Bytes n) (c : Int) (_ : Nat) := domain c xs

theorem body_iff (fits : start + n ≤ count.toNat) (r : Run (Fin n) (Option Unit) Int Unit) :
    body ref xs start r ↔ domain r.initial xs ∧ r.final = r.initial ∧
      r.result = matchByte xs r.initial r.input := by
  unfold body
  refine and_congr_right fun ok => and_congr_right fun _ => ?_
  have x : convertInt .s32 (xs r.input) = xs r.input := promotion_value (ok.2.2 r.input)
  have y : convertInt .s32 (convertInt .u8 r.initial) = convertInt .u8 r.initial :=
    promotion_value (convert_range .u8 _)
  simp only [operands_iff ref xs fits _ ok, and_assoc, exists_and_left, exists_eq_left,compareAt,x,y,
    compareValues,truthInt,matchByte]
  change (r.result = if (if decide (xs r.input = convertInt .u8 r.initial) then (1:Int) else 0) = 1
    then some () else none) ↔ _
  by_cases eq : xs r.input = convertInt .u8 r.initial <;> simp [eq]

variable {ctx : ScopedDraft slots}

theorem checked (fits : start + n ≤ count.toNat) (paid : Admitted ctx (equalByte path needle) n) :
    CContext.Satisfies ctx (traversalSpec (equalByte path needle) (inv xs) (matchByte xs)) (fun _ _ => False)
      (traversals (inv xs) (body ref xs start)) (scanWork (equalByte path needle)) (scanCells (equalByte path needle))
      (charges (equalByte path needle) n) := by
  refine (construct ?_ (fun _ _ h _ => h) paid.accepted paid.additional).2
  intro pos
  apply CContext.satisfies_expr_iff.mpr
  refine ⟨paid.body pos,?_⟩
  constructor
  · intro i c ok
    exact ⟨⟨i,c,matchByte xs c i,c,()⟩,(body_iff ref xs fits _).mpr ⟨ok,rfl,rfl⟩,rfl,rfl⟩
  · exact fun r hr => ((body_iff ref xs fits r).mp hr).1
  · intro r hr
    obtain ⟨_,same,out⟩ := (body_iff ref xs fits r).mp hr
    exact ⟨out,same⟩
  · exact fun _ _ _ h => h.elim
  · exact fun _ _ => trivial
  · exact fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩
  · intro _ h
    cases h

/-- Erase the unit payload. All observations of the typed operands
satisfy the original memchr behavior, including the precise history.
The continuation theorem prefix_reads can use this very same trace. -/
theorem reference (fits : start + n ≤ count.toNat)
    {r : Run Unit (Option (Fin n × Unit)) Int (List Nat)}
    (run : traversals (inv xs) (body ref xs start) r) :
    runs n ⟨r.initial,xs,r.result.map Prod.fst,xs,r.history⟩ ∧
    r.result.map Prod.fst = memchr xs r.initial ∧
    Visits (matchByte xs r.initial) 0 r.result r.history := by
  obtain ⟨ok,_,q,v,actual⟩ := run
  have mapped := v.map id (matchByte xs r.initial) (by
    intro j hj
    have eq := ((body_iff ref xs fits _).mp (actual j hj)).2.2
    simpa using eq.symm)
  have eq : r.result.map (Prod.map id id) = r.result := by cases r.result <;> rfl
  rw [eq] at mapped
  exact ⟨⟨ok,rfl,_,mapped,rfl⟩, congrArg (Option.map Prod.fst) mapped.spec.1, mapped⟩

end LeanC.LibcLoop

namespace LeanC.LibcLimits
abbrev pairSlots := [CPointerType CUInt8Type,CPointerType CUInt8Type,CUInt64Type]

end LeanC.LibcLimits

namespace LeanC.LibcDifference
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Heap LeanC.LibcLimits
abbrev byte := ScalarDecl.integer (.fixed .u8)

abbrev Root := CVarRef (ScopedDraft pairSlots) (CPointerType byte.type)
def index : IntegerTerm (ScopedDraft pairSlots) (.fixed .u64) := .temp ⟨2,rfl⟩
def path (base : Root) := (Pointer.var (d := byte) base).add
  (.integer index)

def sub {a b : CExpr (ScopedDraft pairSlots) (CPointerType CUInt8Type)}
    (_ : Pointer byte a) (_ : Pointer byte b) : CExpr (ScopedDraft pairSlots) CInt32Type :=
  .binop CSubOp.sub (.deref a) (.deref b)

end LeanC.LibcDifference

namespace LeanC.LibcLimits
open LeanC LeanC.BoundedScan LeanC.Native.Heap LeanC.LibcDifference

/-- The source heap bounds every fitting slice, including the empty suffix. -/
theorem extent_bound {h : CHeap scalarTarget} {count : Int} {start n : Nat}
    (ref : CDynamicMemoryBlock h ⟨byte,count⟩) (fits : start + n ≤ count.toNat) :
    start + n ≤ 18446744073709551615 := by
  obtain ⟨allocation⟩ := h.valid _ _ ref.live
  have layout : scalarLayout byte = allocation.layout := Option.some.inj allocation.layoutOf
  have bound := allocation.fits
  rw [← layout] at bound
  change count.toNat * 1 ≤ 18446744073709551615 at bound
  omega

/-- Derive the expression from the same pointer paths whose evaluation
occurs in the comparison contract. -/
def difference := sub (path ⟨0,rfl⟩) (path ⟨1,rfl⟩)


end LeanC.LibcLimits

namespace LeanC.LibcDifference
open LeanC LeanC.BoundedScan LeanC.Contracts LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.Native LeanC.Native.Heap
open LeanC.LibcLimits LeanC.LibcScan
variable {n : Nat} {h : CHeap scalarTarget} {w : Contents} {count : Int}
    {ref : CDynamicMemoryBlock h ⟨byte,count⟩} {start : Nat} {xs ys : Bytes n}

/-- A slice is a statement about existing contents. Equal addresses in
two slices cannot stand for different mathematical bytes. -/
def Slice (w : Contents) (ref : CDynamicMemoryBlock h ⟨byte,count⟩)
    (start : Nat) (xs : Bytes n) :=
  start + n ≤ count.toNat ∧ ∀ i : Fin n, w ref.id (start + i.val) = some (xs i)

theorem Slice.range (s : Slice w ref start xs) (ok : ValidContents h w) (i : Fin n) :
    InRange .u8 (xs i) :=
  ok ref ⟨start + i.val,by have := s.1; omega⟩ (s.2 i)

theorem Slice.bound (s : Slice w ref start xs) : start + n ≤ 18446744073709551615 := by
  exact extent_bound ref s.1

theorem Slice.length (s : Slice w ref start xs) : InRange .u64 n := by
  have := s.bound
  change 0 ≤ (n : Int) ∧ (n : Int) < 18446744073709551616
  omega

def bindings (i : Fin n) : IntegerBindings := fun j => if j = 2 then some (.u64,i.val) else none

def operand (w : Contents) (ref : CDynamicMemoryBlock h ⟨byte,count⟩)
    (start : Nat) (base : Root) (i : Fin n) (x : Int) :=
  ∃ j t, Pointer.EvalIn (bindings i) count.toNat start (path base) j t ∧ read? w ref j = some x

theorem Slice.operand_iff (s : Slice w ref start xs) (base : Root) (i : Fin n) (x : Int) :
    operand w ref start base i x ↔ x = xs i := by
  have fit := s.1
  have ix : InRange .u64 i.val := by
    have := s.bound
    change 0 ≤ (i.val : Int) ∧ (i.val : Int) < 18446744073709551616
    omega
  have addr : Pointer.EvalIn (bindings i) count.toNat start (path base) (start+i.val) 0 :=
    .add (.var (by omega)) (.integer (.temp _ rfl ix)) (by omega) (by omega)
  have load : read? w ref (start+i.val : Nat) = some (xs i) :=
    read_some.mpr ⟨⟨_,by omega⟩,rfl,s.2 i⟩
  constructor
  · rintro ⟨j,t,p,e⟩
    rw [(p.unique addr).1] at e
    exact Option.some.inj (e.symm.trans load)
  · rintro rfl
    exact ⟨_,_,addr,load⟩

theorem subtract {x y : Int} (a : InRange .u8 x) (b : InRange .u8 y) :
    ringAt .differenceOp .s32 x y = some (x-y) := by
  rw [ringAt,show convertInt .s32 x = x from promotion_value a,
    show convertInt .s32 y = y from promotion_value b]
  apply checkInt_some.mpr
  refine ⟨rfl,?_⟩
  change 0 ≤ x ∧ x < 256 at a
  change 0 ≤ y ∧ y < 256 at b
  change -2147483648 ≤ x-y ∧ x-y < 2147483648
  omega

variable {count' : Int} {other : CDynamicMemoryBlock h ⟨byte,count'⟩} {offset : Nat}

/-- Both paths evaluate at the same cursor in the same heap description. -/
def body (w : Contents) (ref : CDynamicMemoryBlock h ⟨byte,count⟩)
    (other : CDynamicMemoryBlock h ⟨byte,count'⟩) (start offset : Nat) :
    Probes n Unit Int := fun r =>
  ∃ x y z, operand w ref start ⟨0,rfl⟩ r.input x ∧ operand w other offset ⟨1,rfl⟩ r.input y ∧
    ringAt .differenceOp .s32 x y = some z ∧ r.result = if z = 0 then none else some z

theorem body_iff (ok : ValidContents h w) (a : Slice w ref start xs) (b : Slice w other offset ys)
    (r : Run (Fin n) (Option Int) Unit Unit) :
    body w ref other start offset r ↔ r.result = LibcScan.difference xs ys r.input := by
  simp [body, a.operand_iff, b.operand_iff, subtract (a.range ok r.input) (b.range ok r.input),
    LibcScan.difference]

def inv (_ : Unit) (_ : Nat) := True

theorem checked (ok : ValidContents h w) (a : Slice w ref start xs) (b : Slice w other offset ys)
    {ctx : ScopedDraft pairSlots} (paid : Admitted ctx LibcLimits.difference n) :
    CContext.Satisfies ctx
      (traversalSpec LibcLimits.difference inv (fun _ => LibcScan.difference xs ys)) (fun _ _ => False)
      (traversals inv (body w ref other start offset)) (scanWork LibcLimits.difference)
      (scanCells LibcLimits.difference) (charges LibcLimits.difference n) := by
  refine (construct ?_ (fun _ _ h _ => h) paid.accepted paid.additional).2
  intro pos
  apply CContext.satisfies_expr_iff.mpr
  refine ⟨paid.body pos,?_⟩
  constructor
  · intro i s _
    exact ⟨⟨i,s,LibcScan.difference xs ys i,s,()⟩,(body_iff ok a b _).mpr rfl,rfl,rfl⟩
  · exact fun _ _ => trivial
  · exact fun r hr => ⟨(body_iff ok a b r).mp hr,rfl⟩
  · exact fun _ _ _ h => h.elim
  · exact fun _ _ => trivial
  · exact fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩
  · intro _ h
    cases h


end LeanC.LibcDifference
