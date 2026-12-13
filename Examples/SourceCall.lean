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
      .derive ⟨trivial,fun _ => ⟨?_,c⟩⟩,True.intro⟩,fun _ => rfl,(ready vs).read,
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
    h.call.resources.transfer rfl,True.intro⟩,h.selected,h.read,h.resources.transfer rfl⟩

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

/-- Charge only the branch that runs. Sequential event counts add,
including when a call occurs inside a converted argument. -/
def eventLaw : SourceLaw EventLimit where
  covers a b := a.count ≤ b.count
  selected := id
  refl _ := Nat.le_refl _
  trans := Nat.le_trans
  empty _ := Nat.zero_le _
  seq := Nat.add_le_add
  yes _ h := Nat.le_trans h (Nat.le_max_left _ _)
  no _ h := Nat.le_trans h (Nat.le_max_right _ _)

/-- Prices for this example's volatile reads, its one kind of store and
its declared callees. Pure arithmetic and return are silent. -/
def prices (calls : List Type → CallSite → EventLimit) : SourceCharges EventLimit where
  literal _ := ⟨0⟩
  variableAt _ _ := ⟨0⟩
  address _ _ := ⟨0⟩
  unary _ _ _ := ⟨0⟩
  binary _ _ _ _ := ⟨0⟩
  conversion := readCharge
  pointerAdd _ _ := ⟨0⟩
  load _ := ⟨0⟩
  index _ _ _ := ⟨0⟩
  field _ _ _ := ⟨0⟩
  invoke := calls
  dispatch := ⟨0⟩
  store _ := ⟨1⟩
  returning _ := ⟨0⟩

def sampleEvents : EventLimit :=
  SourceCosts.seq (choice.operationCharges none)
    (destination.operationCharges (storeRhs selected.term.expr)) (prices fun _ _ => ⟨0⟩)

end Examples.NativeVolatile

namespace Examples.IntegerSum
open LeanC LeanC.Native
open Examples.NativeResources (EventLimit)
open Examples.NativeVolatile (Scope slots sampleRef reading sampleEvents ctx prices eventLaw)

abbrev params := IntegerCall.parameters Kinds
def ref : CVarRef Scope (CFunctionType params false CInt32Type) := ⟨6,rfl⟩
def operands (j : Fin (IntegerCall.parameterTypes Kinds).length) :
    @CExpr Scope _ ((IntegerCall.parameterTypes Kinds).get j) (params.witnessAt j) :=
  match j with
  | ⟨0,_⟩ => (.cast reading (.integer .I8 false) : CExpr Scope CUInt8Type)
  | ⟨1,_⟩ => (.cast reading (.integer .I16 false) : CExpr Scope CUInt16Type)

def invocation := callee.invoke ref rfl operands

/-- This scope has a sampler and a pure addition. The linked example
proves the projected counts bound the actual histories of these calls. -/
def model := prices fun _ site =>
  if site.slot = sampleRef.toNat then sampleEvents else ⟨0⟩

def eventBound := invocation.operationCharges none model

theorem source_cost (n : Nat) : exprTimeFn invocation n = 31 ∧ exprMemFn invocation n = 2 ∧
    sampleEvents.count = 3 ∧ eventBound.count = 6 := ⟨rfl,rfl,rfl,rfl⟩

abbrev budget (work cells : Nat) :=
  (ctx 0).requiring (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

abbrev limited (c : Scope) (cap : Nat) := c.limiting model eventLaw ⟨cap⟩

abbrev Admitted (c : Scope) (cap : Nat) :=
  CExpr.ResourceProof (limited c cap) invocation

theorem fits_iff (work cells cap : Nat) :
    Admitted (budget work cells) cap ↔ 31 ≤ work ∧ 2 ≤ cells ∧ 6 ≤ cap := by
  constructor
  · intro cost
    have fits := cost.accepted.2 0
    exact ⟨fits.1,fits.2,cost.additional.2⟩
  rintro ⟨w,c,e⟩
  exact .derive ⟨trivial,fun _ => ⟨w,c⟩⟩ ⟨trivial,e⟩

theorem admitted : Admitted (budget 31 2) 6 :=
  sourceResources

theorem accounted (work cells cap : Nat) :
    callee.Accounted (limited (budget work cells) cap) ref.toNat :=
  sourceCosts

variable {work cells cap : Nat}

/-- The same three requested bounds hold on either inner call. -/
theorem Admitted.sample (permit : Admitted (budget work cells) cap) :
    CExpr.ResourceProof (limited (budget work cells) cap) reading := by
  obtain ⟨t,m,e⟩ := (fits_iff _ _ _).mp permit
  exact .derive ⟨trivial,fun _ => ⟨Nat.le_trans (by decide : 11 ≤ 31) t,
      Nat.le_trans (by decide : 0 ≤ 2) m⟩⟩
    ⟨trivial,Nat.le_trans (by decide : 3 ≤ 6) e⟩

open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Resource

/-- A third sample is the left operand. The entire call above supplies the
right operand. Both operands convert to unsigned 32 bits before arithmetic. -/
def binary (op : RingOp) :=
  (BinaryInteger.ring (k := .u32) op rfl).source
    (.cast reading (.integer .I32 false)) (.cast invocation (.integer .I32 false))

abbrev BinaryAdmitted (op : RingOp) (c : Scope) (cap : Nat) :=
  CExpr.ResourceProof (limited c cap) (binary op)

theorem binary_fits_iff (op : RingOp) (work cells cap : Nat) :
    BinaryAdmitted op (budget work cells) cap ↔ 45 ≤ work ∧ 2 ≤ cells ∧ 9 ≤ cap := by
  cases op <;> constructor
  all_goals
    first
    | intro h
      exact ⟨(h.accepted.2 0).1,(h.accepted.2 0).2,h.additional.2⟩
    | rintro ⟨w,c,e⟩
      exact .derive ⟨trivial,fun _ => ⟨w,c⟩⟩ ⟨trivial,e⟩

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

/-- A second source resource counts writes, returns and dispatches.
Its rules do not depend on the target frame or instruction sequence. -/
def countLaw : SourceLaw ExactCount where
  covers a b := a.val ≤ b.val
  selected := id
  refl _ := Nat.le_refl _
  trans := Nat.le_trans
  empty _ := Nat.zero_le _
  seq := Nat.add_le_add
  yes _ h := Nat.le_trans h (Nat.le_max_left _ _)
  no _ h := Nat.le_trans h (Nat.le_max_right _ _)

def counts (calls : List Type → CallSite → ExactCount) : SourceCharges ExactCount where
  literal _ := ⟨0⟩
  variableAt _ _ := ⟨0⟩
  address _ _ := ⟨0⟩
  unary _ _ _ := ⟨0⟩
  binary _ _ _ _ := ⟨0⟩
  conversion _ := ⟨0⟩
  pointerAdd _ _ := ⟨0⟩
  load _ := ⟨0⟩
  index _ _ _ := ⟨0⟩
  field _ _ _ := ⟨0⟩
  invoke := calls
  dispatch := ⟨1⟩
  store _ := ⟨1⟩
  returning _ := ⟨1⟩

/-- Both bodies are call-free. Derive the call prices from the existing
executable definitions. No operation counts are inputs to the model. -/
def leafCounts := counts (fun _ _ => ⟨0⟩)

def callerCounts := counts fun _ site =>
  if site.slot = shiftRef.toNat then
    (CFunc.withSteps.{0} advance allowed.admitted).price .steps leafCounts
  else
    (scalarDefinition consume.scalar allowed.ready).price .defined leafCounts

abbrev counting (cap : Nat) :=
  (limited 39 3).limiting callerCounts countLaw ⟨cap⟩

theorem counted_iff (cap : Nat) :
    Copy.Applied advance shiftRef data consume.scalar sumRef (counting cap) ↔ 10 ≤ cap := by
  constructor
  · exact fun h => h.resources.additional.2
  intro bound
  have inner := Nat.le_trans (by decide : 4 ≤ 10) bound
  have returned := Nat.le_trans (by decide : 1 ≤ 10) bound
  refine ⟨allowed.distinct,allowed.admitted,allowed.valid,?_,
    .derive allowed.invocation.accepted ⟨trivial,inner⟩,
    ⟨trivial,Nat.le_refl 3⟩,⟨trivial,Nat.le_refl 1⟩,?_⟩
  · exact ⟨.derive allowed.ready.resources.accepted
      ⟨⟨trivial,Nat.zero_le _⟩,⟨trivial,returned⟩⟩,allowed.ready.domain⟩
  · exact .derive allowed.resources.accepted ⟨trivial,bound⟩

theorem counted : Copy.Applied advance shiftRef data consume.scalar sumRef (counting 10) :=
  ⟨allowed.distinct,allowed.admitted,allowed.valid,⟨sourceResources,allowed.ready.domain⟩,
    sourceResources,sourceCosts,sourceCosts,sourceResources⟩

/-- Increasing the outer cap cannot fix a model that silently prices
the table-writing function at zero. -/
theorem underpriced (cap : Nat) :
    ¬ Copy.Applied advance shiftRef data consume.scalar sumRef
      ((limited 39 3).limiting leafCounts countLaw ⟨cap⟩) := by
  intro h
  have bad : 3 ≤ 0 := h.accounted.2
  omega

end Examples.CopyIndex

namespace Examples.IntegerSum
open LeanC LeanC.Native
open Examples.CopyIndex (countLaw leafCounts)
open Examples.NativeVolatile (reading eventLaw)

/-- The same invocation under two source models. One counts observable
events and the other counts dispatches in this call tree. -/
def dispatches : SourceCharges ExactCount :=
  {leafCounts with store := fun _ => ⟨0⟩, returning := fun _ => ⟨0⟩}

theorem stacked_iff (work cells events calls : Nat) :
    CExpr.ResourceProof ((limited (budget work cells) events).limiting dispatches countLaw ⟨calls⟩)
      invocation ↔ (31 ≤ work ∧ 2 ≤ cells ∧ 6 ≤ events) ∧ 3 ≤ calls := by
  exact (CExpr.ResourceProof.limiting_iff countLaw dispatches).trans
    (and_congr_left' (fits_iff _ _ _))

theorem stacked :
    CExpr.ResourceProof ((limited (budget 31 2) 6).limiting dispatches countLaw ⟨3⟩)
      invocation := sourceResources

theorem repeated :
    let c := limited (budget 31 2) 3
    CExpr.ResourceProof c reading ∧
      ¬ CExpr.SequenceProof c reading none reading none := by
  intro c
  refine ⟨.derive ⟨trivial,fun _ => ⟨Nat.le_of_ble_eq_true rfl,Nat.zero_le _⟩⟩ ⟨trivial,Nat.le_refl _⟩,?_⟩
  intro h
  have bad : 6 ≤ 3 := h.additional.2
  omega

/-- The consumer has no calls and no writes, but it still returns.
A zero cap accepts its expression and excludes its activation. -/
theorem return_required :
    let c := (ScopedDraft.empty (IntegerCall.parameterTypes Kinds)).limiting leafCounts countLaw ⟨0⟩
    CExpr.ResourceProof c body.term.expr ∧ ¬ CExpr.ResourceProof c.forReturn body.term.expr := by
  intro c
  refine ⟨.derive trivial ⟨trivial,Nat.le_refl _⟩,?_⟩
  intro h
  have bad : 1 ≤ 0 := h.additional.2.2
  omega

end Examples.IntegerSum
