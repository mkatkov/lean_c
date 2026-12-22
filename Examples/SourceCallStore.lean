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
        .derive ⟨trivial,fun _ => ⟨Nat.le_trans (Nat.le_of_ble_eq_true rfl) w,c⟩⟩,(fun _ => True.intro)⟩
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
  Heap.WriteThrough.Prepared ctx fn (.locals pointer arg) handle index unknown input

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
  exact (by decide : ¬ 1 ≤ 0) (a.accounted 0).2

namespace Computed

def writer : Heap.WriteThrough.FunctionRef slots element := ⟨4,rfl⟩
def consumer : Heap.WriteThrough.Consumer slots element (.floating .binary32) := ⟨5,rfl⟩

/-- Select the original checked pointer, then narrow the length itself.
The caller has no variable containing a precomputed pointer or U16. -/
def actuals := Heap.WriteThrough.Actuals.computed chooseAt (fun _ => 0) (count.cast .u16).scalar
def bits (i : Input) := element.stored (input i)

theorem stored (i : Input) : bits i = input i := convert_idem .u16 i.val

abbrev Writes (ctx : ScopedDraft slots) :=
  Heap.WriteThrough.Prepared ctx writer actuals handle index unknown bits

theorem ready : Writes (CExpr.constantLimits slots) :=
  Heap.WriteThrough.computeConstant writer
    (choiceComputes.define handle (fun i => by rw [chosenSlot]; rfl))
    (fun _ => Heap.ValidContents.empty _) (count.cast .u16).scalar

theorem applied : ready.Applied sum consumer ready.inputs :=
  ready.consumeConstant sum consumer ready.inputs

theorem initialized (i : Input) :
    Heap.read? (ready.updated i).contents (handle i) (index i).val = some (input i) :=
  (ready.updated i).read.trans (congrArg some (stored i))

abbrev Nested (ctx : ScopedDraft slots) :=
  ∃ h : Writes ctx, h.Applied sum consumer ready.inputs

abbrev cap (work cells : Nat) :=
  (ScopedDraft.empty slots).requiring (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

theorem limits (work cells : Nat) :
    Nested (cap work cells) ↔ 34 ≤ work ∧ 2 ≤ cells :=
  applied.fits_iff work cells

/-- A budget covering the first call and the second address evaluation
must still cover the complete consumer. -/
theorem denied : ¬ Nested (cap 33 2) ∧ ¬ Nested (cap 34 1) :=
  ⟨fun h => (by decide : ¬ 34 ≤ 33) ((limits 33 2).mp h).1,
   fun h => (by decide : ¬ 2 ≤ 1) ((limits 34 1).mp h).2⟩

/-- A consumer may be defined on a larger domain, but it must be
applied to the actual pair for this input. -/
theorem stale : ¬ ready.Applied sum consumer (fun _ => ready.inputs two) := by
  intro h
  let one : Input := ⟨1,by decide⟩
  have bad := congrArg (fun vs : Pair => (vs 1).val) (h.actual one)
  exact (by decide : (2 : Int) ≠ 1) bad

theorem selected_address (i : Input) (n : Nat) :
    actuals.path.pathCost (actuals.env i) n = CExpr.Usage.exactCost (if i.val = 1 then 5 else 7) 0 := by
  have test := Control.EvalIn.checked previous i
  change chooseAt.pathCost (bindings i) n = _
  unfold chooseAt choice Heap.Pointer.Computes.pointer
  erw [Heap.Pointer.pathCost,CExpr.Usage.branch,test.choice true]
  by_cases one : i.val = 1
  · rw [show i.val-1 = 0 by omega,ite_eq_right (by decide),ite_eq_left one]
    simp only [Heap.Pointer.pathCost,Control.pathCost,previous.term.scalarCost.exact,
      zero.term.scalarCost.exact,CExpr.Usage.unit,CExpr.Usage.seq_exact]
    rfl
  · rw [decide_eq_true (show i.val-1 ≠ 0 by omega),ite_eq_left rfl,ite_eq_right one]
    simp only [Heap.Pointer.pathCost,Control.pathCost,previous.term.scalarCost.exact,
      before.term.scalarCost.exact,CExpr.Usage.unit,CExpr.Usage.seq_exact]
    rfl

/-- The singleton takes a shorter branch on both visits. The context
still has to cover the longer path for the entire input domain. -/
theorem selected (i : Input) (n : Nat) :
    applied.source.usage n (if i.val = 1 then 30 else 34) 2 := by
  have usage := selected_address i n
  have charge := (applied.usage_of_path i n (if i.val = 1 then 5 else 7) (by rw [usage]; exact ⟨rfl,rfl⟩)).2.1
  by_cases one : i.val = 1 <;> simp only [one, ↓reduceIte] at charge ⊢ <;> exact charge

/-- Count pointer additions as well as stores, returns and dispatches.
The original address occurs once per operand. -/
def observations := {leafCounts with pointerAdd := fun _ _ => ⟨1⟩}

abbrev monitored (limit : Nat) :=
  (CExpr.constantLimits slots).limiting (applied.prices observations) countLaw ⟨limit⟩

theorem observation_limit (limit : Nat) : Nested (monitored limit) ↔ 7 ≤ limit := by
  refine (applied.limiting_iff observations countLaw ⟨limit⟩).trans ?_
  exact ⟨fun h => h.2.2.2.2.2,fun b => ⟨Nat.le_trans (by decide : 4 ≤ 7) b,
    Nat.le_trans (by decide : 1 ≤ 7) b,Nat.le_trans (by decide : 5 ≤ 7) b,
    Nat.zero_le _,Nat.le_trans (by decide : 1 ≤ 7) b,b⟩⟩

namespace Successive
open Examples.HeapCall (first)

/-- The second pointer starts at the same root and stays there. Its
value is computed from the length still in the caller's environment. -/
def arg := (previous.cast .u16).scalar
def lastValue (i : Input) := convertInt .u16 (i.val - 1)

theorem pair : ready.ThenWrite base (fun _ => 0) arg handle first :=
  ready.againConstant Examples.HeapCall.Consume.baseReady arg
    (chooseAt.sameOrigin bindings handle (fun _ => 0) base)

theorem second_value (i : Input) :
    (pair.next.updated i).value = lastValue i := convert_idem .u16 (i.val-1)

/-- The two selected cells coincide precisely for lengths one and two.
The first return value must still be saved on those inputs. -/
theorem remaining (i : Input) :
    pair.remaining i = if i.val ≤ 2 then lastValue i else input i := by
  unfold Heap.WriteThrough.Prepared.ThenWrite.remaining
  rw [stored i]
  by_cases le : i.val ≤ 2
  · rw [ite_eq_left le,ite_eq_left (show (handle i).id = (handle i).id ∧
      (index i).val = (first i).val from ⟨rfl,by simp only [index,first]; omega⟩)]
    exact second_value i
  · rw [ite_eq_right le,ite_eq_right (by simp only [index,first]; omega)]

theorem observed (i : Input) :
    Heap.read? (pair.next.updated i).contents (handle i) (index i).val =
      some (if i.val ≤ 2 then lastValue i else input i) ∧
    Heap.read? (pair.next.updated i).contents (handle i) (first i).val = some (lastValue i) :=
  ⟨(pair.observed i).1.trans (congrArg some (remaining i)),
    (pair.observed i).2.trans (congrArg some (second_value i))⟩

abbrev Both (ctx : ScopedDraft slots) :=
  ∃ h : Writes ctx, h.ThenWrite base (fun _ => 0) arg handle first

theorem limits (work cells : Nat) : Both (cap work cells) ↔ 29 ≤ work ∧ 2 ≤ cells :=
  pair.fits_iff work cells

theorem denied : ¬ Both (cap 28 2) ∧ ¬ Both (cap 29 1) :=
  ⟨fun h => (by decide : ¬ 29 ≤ 28) ((limits 28 2).mp h).1,
    fun h => (by decide : ¬ 2 ≤ 1) ((limits 29 1).mp h).2⟩

abbrev counted (limit : Nat) :=
  (CExpr.constantLimits slots).limiting (Heap.WriteThrough.prices writer leafCounts) countLaw ⟨limit⟩

theorem counted_iff (limit : Nat) : Both (counted limit) ↔ 6 ≤ limit := by
  refine (pair.limiting_iff leafCounts countLaw ⟨limit⟩).trans ?_
  have le : 3 ≤ 6 := by decide
  exact ⟨fun h => h.2.2,fun b => ⟨Nat.le_trans le b,Nat.le_trans le b,b⟩⟩

theorem underpriced (limit : Nat) :
    ¬ Both ((CExpr.constantLimits slots).limiting leafCounts countLaw ⟨limit⟩) := by
  rintro ⟨h,_⟩
  exact (by decide : ¬ 2 ≤ 0) h.accounted.2

/-- The sum receives the two returns in source order. At length two
the second write replaces the first cell with 1, but argument zero is 2. -/
theorem applied : ready.Applied sum consumer pair.inputs pair.tail :=
  pair.consumeConstant sum consumer pair.inputs

theorem saved :
    (pair.inputs two 0).val = 2 ∧ (pair.inputs two 1).val = 1 ∧ pair.remaining two = 1 := by
  rw [remaining]
  exact ⟨rfl,rfl,rfl⟩

theorem stale : ¬ ready.Applied sum consumer pair.next.inputs pair.tail := by
  intro bad
  have wrong := congrArg (fun vs : Pair => (vs 0).val) (bad.actual two)
  exact (by decide : (1 : Int) ≠ 2) wrong

abbrev Nested (ctx : ScopedDraft slots) :=
  ∃ h : Writes ctx, h.Applied sum consumer pair.inputs pair.tail

theorem nested_iff (work cells : Nat) :
    Nested (cap work cells) ↔ 38 ≤ work ∧ 2 ≤ cells :=
  applied.fits_iff work cells

theorem selected (i : Input) (n : Nat) :
    applied.source.usage n (if i.val = 1 then 36 else 38) 2 := by
  have left := actuals.usage_of_path writer i n (if i.val = 1 then 5 else 7)
    (by rw [selected_address]; exact ⟨rfl,rfl⟩)
  have right := (Heap.WriteThrough.Actuals.computed base (fun _ => 0) arg).usage_of_path
    writer i n 1 ⟨rfl,rfl⟩
  have run := (applied.usage_of_operands left right (Nat.le_refl _)).1
  by_cases one : i.val = 1 <;> simp only [one, ↓reduceIte] at run ⊢ <;> exact run

theorem nested_denied : ¬ Nested (cap 37 2) ∧ ¬ Nested (cap 38 1) :=
  ⟨fun h => (by decide : ¬ 38 ≤ 37) ((nested_iff 37 2).mp h).1,
    fun h => (by decide : ¬ 2 ≤ 1) ((nested_iff 38 1).mp h).2⟩

/-- The same source model counts two stores, three returns and three
dispatches. The consumer is charged even though both operands fit. -/
abbrev monitored (limit : Nat) :=
  (CExpr.constantLimits slots).limiting (applied.prices leafCounts) countLaw ⟨limit⟩

theorem nested_counted_iff (limit : Nat) : Nested (monitored limit) ↔ 8 ≤ limit := by
  refine (applied.limiting_iff leafCounts countLaw ⟨limit⟩).trans ?_
  have two : 6 ≤ 8 := by decide
  have one := Nat.le_trans (by decide : 3 ≤ 6) two
  exact ⟨fun h => h.2.2.2.2.2,fun b => ⟨Nat.le_trans one b,Nat.le_trans one b,
    Nat.le_trans two b,Nat.zero_le _,Nat.le_trans (by decide : 1 ≤ 8) b,b⟩⟩

theorem missing_consumer (limit : Nat) : ¬ Nested (counted limit) := by
  rintro ⟨_,a⟩
  exact (by decide : ¬ 1 ≤ 0) (a.accounted 0).2

end Successive

end Computed


namespace Effects
open LeanC.Native.Heap.WriteThrough

/-- The selector is either zero or one. Only cell 1+selector has a
known initial value. Cell zero is initialized by the first writer. -/
abbrev Data := Fin 2 × Fin 65536
abbrev count3 : Input := ⟨3,by decide⟩
abbrev array (_ : Data) := handle count3
def zero (_ : Data) : Fin count3.val.toNat := ⟨0,by decide⟩
def dest (i : Data) : Fin count3.val.toNat := ⟨i.1.val,by change i.1.val < 3; omega⟩
def source (i : Data) : Fin count3.val.toNat := ⟨i.1.val+1,by change i.1.val + 1 < 3; omega⟩
abbrev select (i : Data) := (i.1.val : Int)
abbrev payload (i : Data) := (i.2.val : Int)
def env (i : Data) : IntegerBindings := fun j => if j = arg.toNat then some (.u16,select i) else none

def flag : CheckedInteger (ScopedDraft scope) env (.fixed .u16) select :=
  .temp _ arg (fun _ => rfl) (fun i => by change 0 ≤ (i.1.val : Int) ∧ (i.1.val : Int) < 65536; omega)

def one : CheckedInteger (ScopedDraft scope) env (.fixed .u16) (fun _ => 1) := .literal .u16 1
abbrev before (i : Data) := Heap.write (unknown count3) (array i) (source i) (payload i)
abbrev marked (i : Data) := Heap.write (before i) (array i) (zero i) (select i)
abbrev changed (i : Data) := Heap.write (marked i) (array i) (zero i) (payload i)
abbrev final (i : Data) := Heap.write (changed i) (array i) (dest i) (payload i)
abbrev Computes {α : Type} [IsCType α] (a : CExpr (ScopedDraft scope) α) :=
  Evaluation (κ := .u16) fn pointer env array (fun _ => 0) a

def mark : Computes (invokeAt fn (.var pointer) flag.term.expr)
    before marked (.number select) :=
  .call (cell := zero) .base (.integer flag)

abbrev address : CExpr (ScopedDraft scope) (CPointerType element.type) :=
  .ptrAdd (.var pointer) (invokeAt fn (.var pointer) flag.term.expr) rfl

def destination : Computes address before marked (.address (fun i => (dest i).val)) :=
  .shift .base mark (fun _ => Int.zero_add _) (fun i => Nat.le_of_lt (dest i).isLt)

abbrev current : CExpr (ScopedDraft scope) element.type := .deref (.var pointer)

def observed : Computes current marked marked (.number select) :=
  .read (cell := zero) .base (fun _ => ite_eq_left ⟨rfl,rfl⟩)

abbrev position : CExpr (ScopedDraft scope) (CPointerType element.type) :=
  .ptrAdd (.ptrAdd (.var pointer) current rfl) one.term.expr rfl

def lookup : Computes position marked marked (.address (fun i => (source i).val)) :=
  .shift (target := fun i => (source i).val)
    (.shift (target := fun i => (dest i).val) .base observed
      (fun _ => Int.zero_add _) (fun i => Nat.le_of_lt (dest i).isLt))
    (.integer one) (fun i => (Int.natCast_add i.1.val 1).symm) (fun i => Nat.le_of_lt (source i).isLt)

theorem fresh (i : Data) : marked i (array i).id (source i).val = some (payload i) := by
  simp [marked,before,Heap.write,source,zero]

def load : Computes (.deref position) marked marked (.number payload) :=
  .read (cell := source) lookup fresh

abbrev argument := invokeAt fn (.var pointer) (.deref position)

def overwrite : Computes argument marked changed (.number payload) :=
  .call (cell := zero) .base load

/-- The value operand overwrites the slot used to select the destination.
The outer call must retain the earlier address. -/
def tree : Computes (invokeAt fn address argument) before final (.number payload) :=
  .call (cell := dest) destination overwrite

theorem admitted : tree.Admitted (CExpr.constantLimits scope) := by
  refine tree.prepareConstant (Heap.Pointer.defineAt _ array (fun _ => ⟨0,.var (Nat.zero_le _)⟩) (fun _ => rfl)) ?_
  intro i
  exact Heap.ValidContents.write (Heap.ValidContents.empty _) (array i) (source i) (by
    change 0 ≤ (i.2.val : Int) ∧ (i.2.val : Int) < 65536
    omega)

theorem final_reads (i : Data) :
    final i (array i).id (zero i).val = some (payload i) ∧
    final i (array i).id (dest i).val = some (payload i) ∧
    final i (array i).id (source i).val = some (payload i) := by
  simp [final,changed,Heap.write,zero,dest,source,marked,before]

theorem limits (work cells : Nat) :
    tree.Admitted (cap work cells) ↔ 35 ≤ work ∧ 2 ≤ cells :=
  admitted.fits_iff work cells

theorem counted (limit : Nat) :
    tree.Admitted ((CExpr.constantLimits scope).limiting (prices fn Computed.observations)
      countLaw ⟨limit⟩) ↔ 12 ≤ limit :=
  admitted.limiting_iff Computed.observations countLaw ⟨limit⟩


theorem no_prior_read (i : Data) : before i (array i).id (zero i).val = none := by
  simp [before,Heap.write,zero,source,unknown]

theorem cannot_reselect :
    ¬ ∀ i, changed i (array i).id (zero i).val = some (select i) := by
  intro same
  have bad := same (0,3)
  change some (3 : Int) = some 0 at bad
  contradiction

theorem missing_price (limit : Nat) :
    ¬ tree.Admitted ((CExpr.constantLimits scope).limiting Computed.observations countLaw ⟨limit⟩) := by
  intro use
  exact (by decide : ¬ 2 ≤ 0) use.accounted.2


theorem stores (i : Data) : tree.destinations i = [0,0,i.1.val] := rfl

end Effects

end Examples.WriteThrough
