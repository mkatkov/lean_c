import Examples.SourcePointers
import Examples.SourceCall
import Examples.SourceStore
import LeanC.CallOffset

open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.IntegerCall

namespace Examples.MemberCall
open Examples.NativeComposite Examples.NativeUpdates Examples.MemberStore

def negateRef : Callee slots .u8 .s32 := ⟨2,rfl⟩

def low (i : Input) := convertInt .u8 i.2.val

def paramOn {I : Type} (x : I → Int) :
    Body .u8 .u8 x (fun i => convertInt .u8 (x i)) :=
  .temp _ ⟨0,rfl⟩ (fun _ => rfl) (fun _ => convert_range _ _)

def negateOn {I : Type} (x : I → Int) :
    Body .u8 .s32 x (fun i => -convertInt .u8 (x i)) :=
  CheckedInteger.unary .opposite (paramOn x) (by
    intro _ _ i
    have h : 0 ≤ convertInt .u8 (x i) ∧ convertInt .u8 (x i) < 256 := convert_range .u8 (x i)
    change -2147483648 ≤ -convertInt .u8 (x i) ∧ -convertInt .u8 (x i) < 2147483648
    omega)

def param : Body .u8 .u8 (fun i : Input => i.2.val) low := paramOn _
def negate : Body .u8 .s32 (fun i : Input => i.2.val) (fun i => -low i) := negateOn _

theorem call : Prepared limits (.integer rhs.term) bindings (fun i => i.2.val) negateRef negate :=
  prepareConstant _ (fun i => ⟨_,Control.EvalIn.checked rhs i⟩) negateRef negate

theorem store : selected.PreparedCallStore limits (.integer rhs.term) bindings
    (fun i => i.2.val) negateRef negate := selected.prepareCallStoreConstant call

theorem both : store.resources.ThenRead :=
  store.resources.seqConstant (CExpr.constantResources selected.constant)

theorem result (i : Input) :
    selected.observe (convertInt .u8 (-low i)) = some (convertInt .u8 (-low i)) :=
  (store.reload both.second).read i

end Examples.MemberCall

namespace Examples.HeapCall
open Examples.NativeHeap Examples.NativeOffset
open LeanC.Native.Heap.Pointer

def negateRef : Callee slots .s64 .s64 := ⟨2,rfl⟩
def lengthRef : Callee slots .s64 .s64 := ⟨3,rfl⟩

def argument (x : Input → Int) (range : ∀ i, 0 ≤ x i ∧ x i < 9223372036854775808) :
    Body .s64 .s64 x x := by
  have valid (i : Input) : InRange .s64 (x i) := by
    have := range i
    change -9223372036854775808 ≤ x i ∧ x i < 9223372036854775808
    omega
  exact .temp _ ⟨0,rfl⟩ (fun i => by
    change some (IntKind.s64,convertInt .s64 (x i)) = some (IntKind.s64,x i)
    rw [convert_preserves (valid i)]) valid

def negateArgument (x : Input → Int) (range : ∀ i, 0 ≤ x i ∧ x i < 9223372036854775808) :
    Body .s64 .s64 x (fun i => -x i) :=
  CheckedInteger.unary .opposite (argument x range) (by
    intro _ _ i
    have := range i
    change -9223372036854775808 ≤ -x i ∧ -x i < 9223372036854775808
    omega)

def param : Body .s64 .s64 (fun n : Input => n.val) (fun n => n.val) :=
  argument Subtype.val (by intro n; omega)
def negate : Body .s64 .s64 (fun n : Input => n.val) (fun n => -n.val) :=
  negateArgument Subtype.val (by intro n; omega)

theorem call : IntegerCall.Prepared limits (.integer count.term) bindings
    (fun n => n.val) negateRef negate :=
  IntegerCall.prepareConstant _ (fun i => ⟨_,Control.EvalIn.checked count i⟩) negateRef negate

/-- Use the call as data, converting the signed result to the U16 cell. -/
theorem store : PreparedCallStore limits writeAt handle (fun _ => 0) index unknown
    (.integer count.term) bindings (fun n => n.val) negateRef negate :=
  prepareCallStoreConstant call storeReady.defined storeReady.valid

theorem both : store.store.resources.ThenRead :=
  store.store.resources.seqConstant (CExpr.constantResources fun n =>
    ⟨congrArg Nat.succ (writeAt.constant n).1,(writeAt.constant n).2⟩)

def first (n : Input) : Fin n.val.toNat := ⟨0,by omega⟩

/-- Use the same callee as a displacement. The pure prefix reaches one
past the end, then the result of the call moves back to element zero. -/
theorem backToStart :
    CallOffset limits past handle (fun _ => 0) (fun n => n.val.toNat) (fun n => (first n).val)
      (.integer count.term) bindings (fun n => n.val) negateRef negate :=
  CallOffset.prepareConstant pastReady.defined call
    (by intro n; simp only [first]; omega) (fun n => Nat.le_of_lt (first n).isLt)

def narrow := (count.scalar .x86_64).intCast .u16

theorem writeFirst : backToStart.StoreAt unknown narrow :=
  backToStart.prepareStoreConstant (fun _ => Heap.ValidContents.empty _) narrow

theorem again : writeFirst.resources.ThenRead :=
  writeFirst.resources.seqConstant
    (CExpr.fixedResources (CallOffset.memberFixed past (.integer count.term) negateRef negate))

theorem readFirst : backToStart.Read
    (fun i => Heap.write (unknown i) (handle i) (first i) (element.stored (convertInt .u16 i.val)))
    (fun i => element.stored (convertInt .u16 i.val)) := writeFirst.reload again.second

theorem observed (n : Input) :
    element.stored (convertInt .u16 n.val) = convertInt .u16 n.val :=
  convert_preserves (convert_range .u16 _)

theorem endAddress :
    CallOffset limits base handle (fun _ => 0) (fun _ => 0) (fun n => n.val.toNat)
      (.integer count.term) bindings (fun n => n.val) lengthRef param :=
  CallOffset.prepareConstant
    (base.defineAt handle (fun _ => ⟨_,.var (Nat.zero_le _)⟩))
    (IntegerCall.prepareConstant _ (fun i => ⟨_,Control.EvalIn.checked count i⟩) lengthRef param)
    (by intro n; omega) (fun _ => Nat.le_refl _)

theorem noCellAtEnd (cell : ∀ n : Input, Fin n.val.toNat) :
    ¬CallOffset limits base handle (fun _ => 0) (fun _ => 0) (fun n => (cell n).val)
      (.integer count.term) bindings (fun n => n.val) lengthRef param := by
  intro h
  let n : Input := ⟨1,by decide⟩
  have eq := h.step n
  have bound := (cell n).isLt
  omega

abbrev budget (work cells : Nat) :=
  (ScopedDraft.empty slots).requiring (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

abbrev Pair (work cells : Nat) :=
  ∃ h : CallOffset (budget work cells) past handle (fun _ => 0) (fun n => n.val.toNat)
      (fun n => (first n).val) (.integer count.term) bindings (fun n => n.val) negateRef negate,
    ∃ s : h.StoreAt unknown narrow, s.resources.ThenRead

/-- Fifteen units suffice for the store alone. The reload recomputes
the destination, charging the second invocation and reusing one cell. -/
theorem pair_fits_iff (work cells : Nat) :
    Pair work cells ↔ 27 ≤ work ∧ 1 ≤ cells := by
  constructor
  · rintro ⟨_,_,s⟩
    exact s.accepted.2 0
  · rintro ⟨w,c⟩
    have allowed : IntegerCall.Prepared (budget work cells) (.integer count.term) bindings
        (fun n => n.val) negateRef negate :=
      ⟨⟨.derive ⟨trivial,fun _ => ⟨Nat.le_trans (Nat.le_of_ble_eq_true rfl) w,Nat.zero_le _⟩⟩,
          call.arg.domain,call.arg.defined⟩,
        .derive ⟨trivial,fun _ => ⟨Nat.le_trans (Nat.le_of_ble_eq_true rfl) w,c⟩⟩,True.intro⟩
    have destination := CallOffset.prepare pastReady.defined allowed backToStart.step backToStart.inside
      (.derive ⟨trivial,fun _ => ⟨Nat.le_trans (Nat.le_of_ble_eq_true rfl) w,c⟩⟩)
    have stored := destination.prepareStore writeFirst.valid narrow
      (.derive ⟨trivial,fun _ => ⟨Nat.le_trans (show 15 ≤ 27 by decide) w,c⟩⟩)
    exact ⟨destination,stored,stored.resources.seq
      (.derive ⟨trivial,fun _ => ⟨Nat.le_trans (show 12 ≤ 27 by decide) w,c⟩⟩)
      ⟨trivial,fun _ => ⟨w,c⟩⟩⟩

namespace Consume

def stored (n : Input) := convertInt .u16 (-n.val)

theorem range (n : Input) : 0 ≤ stored n ∧ stored n < 9223372036854775808 := by
  have z : 0 ≤ stored n ∧ stored n < 65536 := convert_range .u16 _
  omega

def consumer := argument stored range
def negative := negateArgument stored range

theorem read : store.ThenReadCall lengthRef consumer :=
  store.thenReadCallConstant lengthRef consumer

theorem repeatCall : store.ThenReadCall negateRef negative :=
  store.thenReadCallConstant negateRef negative

theorem wraparound :
    stored ⟨1,by decide⟩ = 65535 ∧ stored ⟨65536,by decide⟩ = 0 ∧
    -stored ⟨65537,by decide⟩ = -65535 := by decide +kernel

theorem costs (n : Nat) :
    read.resources.time.val n = 29 ∧ read.resources.cells.val n = 1 ∧
    repeatCall.resources.time.val n = 31 ∧ repeatCall.resources.cells.val n = 1 :=
  ⟨rfl,rfl,rfl,rfl⟩

theorem numeric : PreparedCallStore (budget 31 1) writeAt handle (fun _ => 0) index unknown
    (.integer count.term) bindings (fun n => n.val) negateRef negate :=
  prepareCallStore (IntegerCall.prepare (Control.prepare _ _ call.arg.defined) negateRef negate)
    storeReady.defined storeReady.valid

theorem allowed : numeric.ThenReadCall negateRef negative :=
  numeric.thenReadCall negateRef negative

theorem necessary {work cells : Nat}
    {prior : PreparedCallStore (budget work cells) writeAt handle (fun _ => 0) index unknown
      (.integer count.term) bindings (fun n => n.val) negateRef negate}
    (admission : prior.ThenReadCall negateRef negative) :
    31 ≤ work ∧ 1 ≤ cells := admission.resources.accepted.2 0

/-- Write by stepping back from one past the end. Read by stepping
forward from the original base, using the same declared slot. -/
theorem forwardRead : store.ThenReadAt readAt handle (fun _ => 0) index negateRef negative :=
  store.thenReadAtConstant readAt handle (fun _ => 0) index negateRef negative
    (readAt.defineAt handle (fun i => ⟨_,read_source i⟩))

/-- The variable alone can denote the destination in isolation. It
cannot simultaneously be the base of the first path for every input. -/
theorem interior : Defined base bindings handle (fun i => (index i).val) (fun i => (index i).val) :=
  base.defineAt handle (fun i => ⟨_,.var (Nat.le_of_lt (index i).isLt)⟩)

theorem incompatible :
    ¬ store.ThenReadAt base handle (fun i => (index i).val) index negateRef negative := by
  intro bad
  have agree := bad.roots ⟨3,by decide⟩
  exact (by decide : (0 : Nat) ≠ 1) (agree rfl).2

/-- The first element is outside the write when the length is three.
The store does not supply a value for a read of that element. -/
theorem missing {z result : Input → Int} (fn : Body .s64 .s64 z result) :
    ¬ store.ThenReadAt base handle (fun _ => 0) first lengthRef fn := by
  intro bad
  have impossible := bad.known ⟨3,by decide⟩
  simp [PreparedCallStore.updated,Heap.write,first,index,unknown] at impossible

def initial (i : Input) := Heap.write (unknown i) (handle i) (first i) 123

theorem initializedStore : PreparedCallStore limits writeAt handle (fun _ => 0) index initial
    (.integer count.term) bindings (fun n => n.val) negateRef negate :=
  prepareCallStoreConstant call storeReady.defined
    (fun i => Heap.ValidContents.write (Heap.ValidContents.empty _) (handle i) (first i) (by change InRange .u16 123; decide))

def observed (i : Input) := if (first i).val = (index i).val then stored i else 123

def consumeFirst := argument observed (by
  intro i
  unfold observed
  split
  · exact range i
  · decide)

theorem baseReady : Defined base bindings handle (fun _ => 0) (fun i => (first i).val) :=
  base.defineAt handle (fun _ => ⟨_,.var (Nat.zero_le _)⟩)

theorem aliasOrNeighbor :
    initializedStore.ThenReadAt base handle (fun _ => 0) first lengthRef consumeFirst :=
  initializedStore.thenReadAtConstant base handle (fun _ => 0) first lengthRef consumeFirst baseReady
    (known := by
      intro i
      simp [PreparedCallStore.updated,Heap.write,initial,observed,stored,apply_ite some])

theorem different_results :
    observed ⟨1,by decide⟩ = 65535 ∧ observed ⟨2,by decide⟩ = 65534 ∧
      observed ⟨3,by decide⟩ = 123 := by decide +kernel

theorem path_costs (n : Nat) :
    forwardRead.resources.time.val n = 31 ∧ forwardRead.resources.cells.val n = 1 ∧
    aliasOrNeighbor.resources.time.val n = 23 ∧ aliasOrNeighbor.resources.cells.val n = 1 :=
  ⟨rfl,rfl,rfl,rfl⟩

theorem limitedStore : PreparedCallStore (budget 23 1) writeAt handle (fun _ => 0) index initial
    (.integer count.term) bindings (fun n => n.val) negateRef negate :=
  prepareCallStore (IntegerCall.prepare (Control.prepare _ _ call.arg.defined) negateRef negate)
    storeReady.defined initializedStore.store.valid

theorem limited : limitedStore.ThenReadAt base handle (fun _ => 0) first lengthRef consumeFirst :=
  limitedStore.thenReadAt base handle (fun _ => 0) first lengthRef consumeFirst baseReady
    (known := aliasOrNeighbor.known)

theorem base_necessary {work cells : Nat}
    {prior : PreparedCallStore (budget work cells) writeAt handle (fun _ => 0) index initial
      (.integer count.term) bindings (fun n => n.val) negateRef negate}
    (admission : prior.ThenReadAt base handle (fun _ => 0) first lengthRef consumeFirst) :
    23 ≤ work ∧ 1 ≤ cells := admission.resources.accepted.2 0

theorem stale : ¬ initializedStore.ThenReadAt base handle (fun _ => 0) first lengthRef
    (argument (fun _ => 123) (by intro; decide)) := by
  intro bad
  have impossible : (123 : Int) = 65535 := by
    have result := bad.observed ⟨1,by decide⟩
    rw [ite_eq_left ⟨rfl,rfl⟩] at result
    exact result
  contradiction

end Consume

end Examples.HeapCall

namespace Examples.WriteThrough
open Examples.NativeHeap Examples.NativeOffset

abbrev scope := [CFunctionType (Heap.WriteThrough.params element) false element.type,
  CPointerType element.type,element.type,
  CFunctionType (ScalarDecl.parameters [element,element]) false (ScalarDecl.floating .binary32).type]

def fn : Heap.WriteThrough.FunctionRef scope element := ⟨0,rfl⟩
def pointer : CVarRef (ScopedDraft scope) (CPointerType element.type) := ⟨1,rfl⟩
def arg : CVarRef (ScopedDraft scope) element.type := ⟨2,rfl⟩

/-- Both the destination position and the U16 input depend on the
existing array length. The caller supplies the converted value. -/
def input (n : Input) := convertInt .u16 n.val

abbrev Writes (ctx : ScopedDraft scope) :=
  Heap.WriteThrough.Prepared ctx fn pointer arg handle index unknown input

abbrev ReadsBack (ctx : ScopedDraft scope) :=
  CExpr.SequenceProof ctx (Heap.WriteThrough.call fn pointer arg) none (.deref (.var pointer)) none

theorem ready : Writes (CExpr.constantLimits scope) :=
  Heap.WriteThrough.prepareConstant fn pointer arg handle index
    (fun _ => Heap.ValidContents.empty _) (fun _ => convert_range _ _)

theorem pair : ReadsBack (CExpr.constantLimits scope) :=
  ready.resources.seqConstant (CExpr.fixedResources fun _ => ⟨rfl,rfl⟩)

theorem written (i : Input) :
    Heap.read? (ready.updated i).contents (handle i) (index i).val = some (input i) :=
  (ready.updated i).read

abbrev cap (work cells : Nat) :=
  (ScopedDraft.empty scope).requiring (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

theorem permitted : Writes (cap 10 2) :=
  Heap.WriteThrough.prepare _ fn pointer arg handle index ready.valid ready.range

/-- A limit sufficient for the entire call can still reject the caller's
next operand. These are source judgments, independent of the target. -/
theorem admitted_iff (work cells : Nat) :
    (Writes (cap work cells) ∧ ReadsBack (cap work cells)) ↔ 12 ≤ work ∧ 2 ≤ cells := by
  constructor
  · exact fun h => h.2.accepted.2 0
  · rintro ⟨w,c⟩
    have ok : Writes (cap work cells) := Heap.WriteThrough.prepare _ fn pointer arg handle index
      ready.valid ready.range ready.apart
      (.derive ⟨trivial,fun _ => ⟨Nat.le_trans (show 10 ≤ 12 by decide) w,c⟩⟩)
    exact ⟨ok,ok.resources.seq
      (.derive ⟨trivial,fun _ => ⟨Nat.le_trans (show 2 ≤ 12 by decide) w,Nat.zero_le _⟩⟩)
      ⟨trivial,fun _ => ⟨w,c⟩⟩⟩

theorem denied : ¬ ReadsBack (cap 10 2) :=
  fun h => (by decide : ¬ 12 ≤ 10) ((admitted_iff 10 2).mp ⟨permitted,h⟩).1

open Examples.CopyIndex (countLaw leafCounts)

abbrev counted (limit : Nat) :=
  (cap 10 2).limiting (Heap.WriteThrough.prices fn leafCounts) countLaw ⟨limit⟩

/-- The extra model counts one assignment, one return and one dispatch.
The function price and the caller's bound both come from the source. -/
theorem counted_iff (limit : Nat) : Writes (counted limit) ↔ 3 ≤ limit := by
  refine ⟨fun h => h.resources.additional.2,fun budget => ?_⟩
  exact Heap.WriteThrough.prepare _ fn pointer arg handle index ready.valid ready.range ready.apart
    (.derive permitted.resources.accepted ⟨trivial,budget⟩)
    ⟨trivial,by rw [← Heap.WriteThrough.priced fn leafCounts]; exact countLaw.refl _⟩

theorem underpriced (limit : Nat) :
    ¬ Writes ((cap 10 2).limiting leafCounts countLaw ⟨limit⟩) := by
  intro h
  exact (by decide : ¬ 2 ≤ 0) h.accounted.2

abbrev Pair := ScalarDecl.Arguments [element,element]

/-- The consumer is defined for all U16 pairs. The caller chooses the
particular pair supplied by the write and the subsequent read. -/
def sum :=
  let saved := CheckedScalarExpr.parameter (ds := [element,element]) (I := Pair) id 0
  let read := CheckedScalarExpr.parameter (ds := [element,element]) (I := Pair) id 1
  (saved.toFloat .binary32).floatArithmetic .sumOp (read.toFloat .binary32)

def ref : Heap.WriteThrough.Consumer scope element (.floating .binary32) := ⟨3,rfl⟩

theorem applied : ready.Applied sum ref ready.inputs :=
  ready.consumeConstant sum ref ready.inputs

abbrev Nested (ctx : ScopedDraft scope) := ∃ h : Writes ctx, h.Applied sum ref ready.inputs

theorem nested_iff (work cells : Nat) :
    Nested (cap work cells) ↔ 21 ≤ work ∧ 2 ≤ cells :=
  applied.fits_iff work cells

theorem insufficient : ¬ Nested (cap 20 2) ∧ ¬ Nested (cap 21 1) :=
  ⟨fun h => (by decide : ¬ 21 ≤ 20) ((nested_iff 20 2).mp h).1,
   fun h => (by decide : ¬ 2 ≤ 1) ((nested_iff 21 1).mp h).2⟩

/-- Count the one store, two returns and two dispatches. The resource
model gives arithmetic and conversions zero weight. -/
theorem observations_iff (limit : Nat) :
    Nested ((CExpr.constantLimits scope).limiting (applied.prices leafCounts) countLaw ⟨limit⟩) ↔
      5 ≤ limit := by
  refine (applied.limiting_iff leafCounts countLaw ⟨limit⟩).trans ?_
  have writer : 3 ≤ 5 := by decide
  exact ⟨fun h => h.2.2.2.2.2,fun b => ⟨Nat.le_trans writer b,Nat.zero_le _,Nat.le_trans writer b,
    Nat.zero_le _,Nat.le_trans (by decide : 1 ≤ 5) b,b⟩⟩

/-- A large overall budget cannot make up for omitting the consumer
from the call charges. -/
theorem missing_consumer (limit : Nat) :
    ¬ Nested ((CExpr.constantLimits scope).limiting (Heap.WriteThrough.prices fn leafCounts)
      countLaw ⟨limit⟩) := by
  rintro ⟨_,a⟩
  exact (by decide : ¬ 1 ≤ 0) a.accounted.2

end Examples.WriteThrough
