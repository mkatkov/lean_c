import Examples.SourcePointers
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

end Consume

end Examples.HeapCall
