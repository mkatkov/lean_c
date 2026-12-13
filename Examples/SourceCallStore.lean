import Examples.SourcePointers
import Examples.SourceStore
import LeanC.CallOffset

open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.IntegerCall

namespace Examples.MemberCall
open Examples.NativeComposite Examples.NativeUpdates Examples.MemberStore

def negateRef : Callee slots .u8 .s32 := ⟨2,rfl⟩

def low (i : Input) := convertInt .u8 i.2.val

def param : Body .u8 .u8 (fun i : Input => i.2.val) low :=
  .temp _ ⟨0,rfl⟩ (fun _ => rfl) (fun _ => convert_range _ _)

def negate : Body .u8 .s32 (fun i : Input => i.2.val) (fun i => -low i) :=
  CheckedInteger.unary .opposite param (by
    intro _ _ i
    have h : 0 ≤ low i ∧ low i < 256 := convert_range .u8 i.2.val
    change -2147483648 ≤ -low i ∧ -low i < 2147483648
    omega)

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

def param : Body .s64 .s64 (fun n : Input => n.val) (fun n => n.val) :=
  .temp _ ⟨0,rfl⟩ (fun n => by
    change some (IntKind.s64,convertInt .s64 n.val) = some (IntKind.s64,n.val)
    rw [convert_preserves (show InRange .s64 n.val from (count.evaluates n).range)])
    (fun n => (count.evaluates n).range)

def negate : Body .s64 .s64 (fun n : Input => n.val) (fun n => -n.val) :=
  CheckedInteger.unary .opposite param (by
    intro _ _ n
    change -9223372036854775808 ≤ -n.val ∧ -n.val < 9223372036854775808
    omega)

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

end Examples.HeapCall
