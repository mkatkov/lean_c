import Examples.Resources
import Examples.SourceArrayField
import LeanC.CallIndex
import LeanC.BinaryInteger
import Examples.SourceObjects

namespace Examples.SourceCall
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open LeanC.Native.Aggregate LeanC.Native.IntegerCall
open Examples.NativeArrayField

def reverseRef : Callee slots .u8 .s64 := ⟨2,rfl⟩

def clipped (i : Input) : Int := (index i).val
def reversed (i : Input) : Fin 3 := ⟨2 - (index i).val,by omega⟩

/-- Pass a guarded I32 through a U8 parameter and return a signed I64. -/
def arg : Body .u8 .u8 clipped (fun i => convertInt .u8 (clipped i)) :=
  .temp _ ⟨0,rfl⟩ (fun _ => rfl) (fun _ => convert_range _ _)

def reverseBody : Body .u8 .s64 clipped (fun i => (reversed i).val) := by
  let diff := CheckedInteger.ring .differenceOp (.literal .s64 2) arg (by
    intro i _
    unfold clipped
    generalize index i = j
    revert j
    decide)
  refine ⟨diff.term,fun i => ?_⟩
  have run := diff.evaluates i
  have same : CheckedInteger.arithmeticResult .s64
      (CheckedInteger.mathResult .differenceOp .s64 2 (convertInt .u8 (clipped i))) =
      (reversed i).val := by
    simp only [clipped,reversed]
    generalize index i = j
    revert j
    decide
  rw [← same]
  exact run

theorem callReady : Prepared limits guardIndex bindings clipped reverseRef reverseBody :=
  prepareConstant guardIndex (fun i => ⟨_,selected i⟩) reverseRef reverseBody

theorem ready (vs : Values) :
    selectedArray.PreparedCall limits (fun _ j => some (data vs j)) guardIndex
      bindings clipped reverseRef reverseBody reversed (fun i => data vs (reversed i)) :=
  selectedArray.prepareCallConstant callReady (fun _ => rfl) (ArrayAccess.reads (fun _ => data_valid vs))


abbrev budget (work cells : Nat) :=
  (ScopedDraft.empty slots).requiring (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

abbrev Allowed (vs : Values) (work cells : Nat) :=
  selectedArray.PreparedCall (budget work cells) (fun _ j => some (data vs j)) guardIndex
    bindings clipped reverseRef reverseBody reversed (fun i => data vs (reversed i))

theorem fits_iff (vs : Values) (work cells : Nat) :
    Allowed vs work cells ↔ 18 ≤ work ∧ 1 ≤ cells := by
  constructor
  · intro h
    exact h.resources.accepted.2 0
  · rintro ⟨w,c⟩
    refine ⟨⟨⟨.derive ⟨trivial,fun _ => ⟨?_,?_⟩⟩,inferInstance,fun i => ⟨_,selected i⟩⟩,
      .derive ⟨trivial,fun _ => ⟨?_,c⟩⟩⟩,fun _ => rfl,(ready vs).read,
      .derive ⟨trivial,fun _ => ⟨w,c⟩⟩⟩
    · exact Nat.le_trans (by exact Nat.le_of_ble_eq_true rfl) w
    · exact Nat.zero_le _
    · exact Nat.le_trans (by exact Nat.le_of_ble_eq_true rfl) w

end Examples.SourceCall

namespace Examples.IntegerSum
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.IntegerCall

abbrev Kinds := [IntKind.u8, .u16]
abbrev Inputs := ParamValues Kinds

def values {x y : Int} (a : InRange .u8 x) (b : InRange .u16 y) : Inputs
  | ⟨0,_⟩ => ⟨x,a⟩
  | ⟨1,_⟩ => ⟨y,b⟩

def sum (v : Inputs) : Int := (v 0).val + (v 1).val

private theorem widened (v : Inputs) :
    InRange .s32 (v 0).val ∧ InRange .s32 (v 1).val ∧ InRange .s32 (sum v) := by
  have a : 0 ≤ (v 0).val ∧ (v 0).val < 256 := (v 0).property
  have b : 0 ≤ (v 1).val ∧ (v 1).val < 65536 := (v 1).property
  change (-2147483648 ≤ (v 0).val ∧ (v 0).val < 2147483648) ∧
    (-2147483648 ≤ (v 1).val ∧ (v 1).val < 2147483648) ∧
    (-2147483648 ≤ sum v ∧ sum v < 2147483648)
  unfold sum
  omega

private theorem promoted (v : Inputs) :
    CheckedInteger.mathResult .sumOp .s32 (v 0).val (v 1).val = sum v := by
  rw [CheckedInteger.mathResult,convert_preserves (widened v).1,convert_preserves (widened v).2.1]
  rfl

/-- The expression and conversions are inferred from the parameter positions.
The only mathematical obligation is that the sum fits signed I32. -/
def body : BodyFor Kinds .s32 id sum := by
  let addition := CheckedInteger.ring .sumOp (argument (ks := Kinds) id 0)
    (argument (ks := Kinds) id 1) (by
      intro v _
      change InRange .s32 (CheckedInteger.mathResult .sumOp .s32 (v 0).val (v 1).val)
      rw [promoted]
      exact (widened v).2.2)
  refine ⟨addition.term,fun v => ?_⟩
  rw [← promoted v]
  exact addition.evaluates v

theorem ready : body.scalar.Prepared (CExpr.constantLimits (parameterTypes Kinds)).forReturn := by
  letI : Nonempty Inputs := ⟨values (x := 0) (y := 0) (by decide) (by decide)⟩
  exact prepareScalarConstant body.scalar

def callee := definition body ready

theorem contract (n : Nat) : callee.Executable ∧ callee.bodyTime n = 5 ∧
    callee.declaredTime n = 6 ∧ callee.declaredMem n = 2 :=
  ⟨.defined,rfl,(costs body ready n).1,(costs body ready n).2⟩

/-- The sum fits five units of work as an expression. Its return
requires one more unit and both parameter cells in the same context. -/
theorem activation_fits (work cells : Nat) :
    body.scalar.Prepared ((ScopedDraft.empty (parameterTypes Kinds)).requiring
      (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)).forReturn ↔
      6 ≤ work ∧ 2 ≤ cells :=
  (scalar_fits_iff body.scalar work cells).trans
    ⟨fun h => h.2,fun h => ⟨ready.domain,h⟩⟩

end Examples.IntegerSum

namespace Examples.SourceCall
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.IntegerCall
open Examples.NativeArrayField

def identityRef : Callee slots .s32 .s32 := ⟨3,rfl⟩
def identityBody : Body .s32 .s32 clipped (fun i => convertInt .s32 (clipped i)) :=
  argument (ks := [.s32]) (fun i => singleton .s32 (clipped i)) 0

theorem identityReady : Prepared limits guardIndex bindings clipped identityRef identityBody :=
  prepareConstant guardIndex (fun i => ⟨_,selected i⟩) identityRef identityBody

abbrev monitoredLimits := CContext.setResource limits (Examples.NativeResources.EventLimit.mk 0)

theorem identityIndex (vs : Values) :
    selectedArray.PreparedCall monitoredLimits (fun _ j => some (data vs j)) guardIndex
      bindings clipped identityRef identityBody index (fun i => data vs (index i)) := by
  have h := selectedArray.prepareCallConstant (values := fun _ : Input => fun j => some (data vs j))
    (value := fun i => data vs (index i)) identityReady
    (index := index) (fun i => convert_preserves (show InRange .s32 (clipped i) from (selected i).range))
    (Aggregate.ArrayAccess.reads (fun _ => data_valid vs))
  exact ⟨⟨⟨h.call.arg.resources.transfer rfl,h.call.arg.domain,h.call.arg.defined⟩,
    h.call.resources.transfer rfl⟩,h.selected,h.read,h.resources.transfer rfl⟩

end Examples.SourceCall

namespace Examples.NativeVolatile
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open Examples.NativeResources (EventLimit)

/-- Two signed 32-bit inputs, one unsigned byte output, and two temporaries. -/
abbrev signed := ScalarDecl.integer (.fixed .s32)
abbrev byte := ScalarDecl.integer (.fixed .u8)
abbrev slots := [CTypeQualificationVolatile CInt32Type, CTypeQualificationVolatile CInt32Type,
  CTypeQualificationVolatile CUInt8Type, CInt32Type, CInt32Type,
  CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false CInt32Type,
  CFunctionType (CVarScope.cons CUInt8Type (.cons CUInt16Type .nil)) false CInt32Type]
abbrev Scope := ScopedDraft slots
def flag : CVarRef Scope (CTypeQualificationVolatile signed.type) := ⟨0,rfl⟩
def data : CVarRef Scope (CTypeQualificationVolatile signed.type) := ⟨1,rfl⟩
def sink : CVarRef Scope (CTypeQualificationVolatile byte.type) := ⟨2,rfl⟩
abbrev ctx (n : Nat) := CContext.setResource (ScopedDraft.empty slots) (EventLimit.mk n)

def missing : CheckedInteger Scope (fun _ : Unit => fun _ => none) (.fixed .s32) (fun _ => -1) :=
  .literal .s32 (-1)

abbrev Value := {x : Int // InRange .s32 x}
def bindings (z : Value) : IntegerBindings := fun j => if j = 4 then some (.s32,z.val) else none
def selected : CheckedInteger Scope bindings (.fixed .s32) Subtype.val :=
  .temp _ ⟨4,rfl⟩ (fun _ => rfl) (fun z => z.property)

def prototype : CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false CInt32Type := .mk

def choice : CExpr Scope CInt32Type :=
  .tern (Volatile.source (d := signed) flag) (Volatile.source (d := signed) data) missing.term.expr

def destination : CExpr Scope (CTypeQualificationVolatile byte.type) := .var sink

/-- The source contract includes the selected read, assignment and return.
The statement sequence still uses an assumed contract at the source level.
Its Clight implementation has a separate return theorem. -/
def sampleContract : CFunc.{0} :=
  let result := selected.term.expr
  let write := storeRhs result
  let work := CResource.seqCombine (choice.sequenceCost none destination write CExpr.work ⟨fun _ => 1⟩)
    (returnTime (exprTimeCost result))
  let cells := CResource.seqCombine (choice.sequenceCost none destination write CExpr.scratch CResource.zero)
    (returnMem (exprMemCost result))
  mkLeafFunc prototype work.val cells.val

abbrev Sample := CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false CInt32Type
def sampleRef : CVarRef Scope Sample := ⟨5,rfl⟩
def reading := sampleContract.invoke sampleRef rfl (fun i => Fin.elim0 i)

/-- Only a volatile read conversion contributes a read event. The store
has its own event charge. The branch combines its arms by maximum. -/
private def readCharge {α β : Type} : ValidCast α β → EventLimit
  | .readInteger .. | .readChar | .readFloat _ => ⟨1⟩
  | _ => CResource.zero

def readEvents {α : Type} [IsCType α] : CExpr Scope α → EventLimit
  | @CExpr.cast _ _ _ _ _ _ _ op => readCharge op
  | _ => CResource.zero

def sampleEvents : EventLimit :=
  choice.sequenceCost none destination (storeRhs selected.term.expr) readEvents ⟨1⟩

end Examples.NativeVolatile

namespace Examples.IntegerSum
open LeanC LeanC.Native
open Examples.NativeResources (EventLimit)
open Examples.NativeVolatile (Scope slots sampleRef reading sampleEvents ctx)

abbrev params := IntegerCall.parameters Kinds
def ref : CVarRef Scope (CFunctionType params false CInt32Type) := ⟨6,rfl⟩
def operands (j : Fin (IntegerCall.parameterTypes Kinds).length) :
    @CExpr Scope _ ((IntegerCall.parameterTypes Kinds).get j) (params.witnessAt j) :=
  match j with
  | ⟨0,_⟩ => (.cast reading (.integer .I8 false) : CExpr Scope CUInt8Type)
  | ⟨1,_⟩ => (.cast reading (.integer .I16 false) : CExpr Scope CUInt16Type)

def invocation := callee.invoke ref rfl operands

/-- This example has two callees. The addition is pure and the sample
contract is charged at each nested invocation, including converted operands. -/
def eventCharge {α : Type} [IsCType α] : CExpr Scope α → EventLimit
  | .invoke r .. => if r.toNat = sampleRef.toNat then sampleEvents else CResource.zero
  | _ => CResource.zero

def eventBound := invocation.resource eventCharge

theorem source_cost (n : Nat) : exprTimeFn invocation n = 31 ∧ exprMemFn invocation n = 2 ∧
    sampleEvents.count = 3 ∧ eventBound.count = 6 := ⟨rfl,rfl,rfl,rfl⟩

abbrev budget (work cells : Nat) :=
  (ctx 0).requiring (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

def Admitted (c : Scope) (cap : Nat) :=
  CExpr.ResourceProof c invocation ∧ eventBound.count ≤ cap

theorem fits_iff (work cells cap : Nat) :
    Admitted (budget work cells) cap ↔ 31 ≤ work ∧ 2 ≤ cells ∧ 6 ≤ cap := by
  constructor
  · rintro ⟨cost,h⟩
    have fits := cost.accepted.2 0
    exact ⟨fits.1,fits.2,h⟩
  rintro ⟨w,c,e⟩
  exact ⟨.derive ⟨trivial,fun _ => ⟨w,c⟩⟩,e⟩

theorem admitted : Admitted (budget 31 2) 6 :=
  (fits_iff _ _ _).mpr ⟨Nat.le_refl _,Nat.le_refl _,Nat.le_refl _⟩

variable {work cells cap : Nat}

/-- The same requested work and memory limits hold on either inner call. -/
theorem Admitted.sample (permit : Admitted (budget work cells) cap) :
    CExpr.ResourceProof (budget work cells) reading := by
  refine .derive ⟨trivial,fun n => ?_⟩
  obtain ⟨t,m⟩ := permit.1.accepted.2 n
  exact ⟨Nat.le_trans (by exact Nat.le_of_ble_eq_true rfl) t,Nat.le_trans (by exact Nat.le_of_ble_eq_true rfl) m⟩

open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Resource

/-- A third sample is the left operand. The entire call above supplies the
right operand. Both operands convert to unsigned 32 bits before arithmetic. -/
def binary (op : RingOp) :=
  (BinaryInteger.ring (k := .u32) op rfl).source
    (.cast reading (.integer .I32 false)) (.cast invocation (.integer .I32 false))

def BinaryAdmitted (op : RingOp) (c : Scope) (cap : Nat) :=
  CExpr.ResourceProof c (binary op) ∧ ((binary op).resource eventCharge).count ≤ cap

theorem binary_fits_iff (op : RingOp) (work cells cap : Nat) :
    BinaryAdmitted op (budget work cells) cap ↔ 45 ≤ work ∧ 2 ≤ cells ∧ 9 ≤ cap := by
  cases op <;> constructor
  all_goals
    first
    | intro h
      exact ⟨(h.1.accepted.2 0).1,(h.1.accepted.2 0).2,h.2⟩
    | rintro ⟨w,c,e⟩
      exact ⟨.derive ⟨trivial,fun _ => ⟨w,c⟩⟩,e⟩

theorem BinaryAdmitted.inner {op : RingOp} (permit : BinaryAdmitted op (budget work cells) cap) :
    Admitted (budget work cells) cap := by
  obtain ⟨t,m,e⟩ := (binary_fits_iff _ _ _ _).mp permit
  exact (fits_iff _ _ _).mpr ⟨Nat.le_trans (by decide) t,m,Nat.le_trans (by decide) e⟩

theorem binaryAdmitted (op : RingOp) : BinaryAdmitted op (budget 45 2) 9 :=
  (binary_fits_iff _ _ _ _).mpr (by decide)

end Examples.IntegerSum

namespace Examples.CopyIndex
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Static
open LeanC.Native.IntegerCall
open Examples.IntegerSum (Kinds sum)

/-- Shift the first two cells right. The first invocation returns the
original middle cell. The second returns the original first cell. -/
def advance : Returning lit (fun s => Copy.updated lit src middle (Copy.updated lit middle dst s))
    (fun s => convertInt .s32 (s dst)) :=
  ⟨.seq (.one (.copy middle dst)) (.one (.copy src middle)),.cell dst⟩

def inputs (i : Fin 3) := Copy.actualValues advance Kinds (data i)
def total (i : Fin 3) := sum (inputs i)

theorem ordered :
    (∀ i, (inputs i 0).val = 0 ∧ (inputs i 1).val = (i.val : Int)) ∧
    (∀ i, total i = (i.val : Int)) ∧
    (∀ i j, Copy.afterCalls advance Kinds (data i) j = (i.val : Int)) := by
  decide +kernel

def consume : BodyFor Kinds .s32 inputs total :=
  ⟨IntegerSum.body.term,fun i => IntegerSum.body.evaluates (inputs i)⟩

abbrev pairSlots := [Copy.Signature,CFunctionType (parameters Kinds) false CInt32Type]
def shiftRef : Copy.Callee pairSlots := ⟨0,rfl⟩
def sumRef : CVarRef (ScopedDraft pairSlots) (CFunctionType (parameters Kinds) false CInt32Type) := ⟨1,rfl⟩

abbrev limited (work cells : Nat) :=
  (ScopedDraft.empty pairSlots).requiring (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

theorem constant : Copy.Applied advance shiftRef data consume.scalar sumRef (constantContext pairSlots) :=
  Copy.applyConstant advance shiftRef data consume.scalar sumRef (by decide) ready.admitted.writable ready.valid

theorem limits (work cells : Nat) :
    Copy.Applied advance shiftRef data consume.scalar sumRef (limited work cells) ↔
      39 ≤ work ∧ 3 ≤ cells := by
  apply Iff.trans (Copy.applied_iff advance shiftRef data consume.scalar sumRef work cells)
  constructor
  · exact fun h => ⟨h.2.2.2.2.2.2.1,h.2.2.2.2.2.1⟩
  · rintro ⟨t,m⟩
    exact ⟨constant.distinct,ready.admitted.writable,ready.domain,ready.valid,
      Nat.le_trans (by decide : 15 ≤ 39) t,m,t,Nat.le_trans (by decide : 2 ≤ 3) m⟩

theorem allowed : Copy.Applied advance shiftRef data consume.scalar sumRef (limited 39 3) :=
  (limits 39 3).mpr ⟨Nat.le_refl _,Nat.le_refl _⟩

end Examples.CopyIndex
