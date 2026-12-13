import LeanC.Native.AllocationConstruction
import Examples.SourcePointers
import LeanC.Construction
import Examples.NativeIndex
import LeanC.Native.HeapCalls
import LeanC.Native.CertifiedOffset

namespace Examples.NativeHeap
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open Examples.NativeResources (EventLimit observable)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

abbrev ctx := CContext.setResource (ScopedDraft.empty slots) (EventLimit.mk 0)
abbrev rules : Rules ctx.rs := .cons observable .nil

def store := certifyHeapStoreIn (resources := sourceResources) ctx rules (dst := .fixed .u16) ptr count
def read := certifyHeapReadIn (resources := sourceResources) ctx rules (d := element) ptr (tempId slots.length) (by decide)

instance (cap : EventLimit) (ef) : HistoryLaw (callHistory ef) observable cap where
  sound _ _ h := by
    obtain ⟨_, _, _, _, _, rfl⟩ := h
    exact Nat.zero_le _

def countCode := certifyInteger count (count.scalar.prepare ctx)
def allocate := Heap.mallocCode (tempId 1) (tempId 3) element countCode.val
abbrev releaseCtx := (ctx.requiring (.time TimeComplexity_O1)).requiring (.memory MemoryComplexity_O1)
def releasedCode := (Heap.prepareRelease releaseCtx ptr).deliver rules
def release := releasedCode.val
def body := statement.Ssequence allocate (.Ssequence store.code (.Ssequence read.code release))

def locals := [(tempId 0, intType .s64),
  (tempId 1, CompCert4Lean.Cfrontend.Ctypes.type.Tpointer (intType .u16) CompCert4Lean.Cfrontend.Ctypes.noattr),
  (tempId slots.length, intType .u16)]

def startTemps (n : Input) := PTree.set (tempId 0) (intValue .s64 n.val) (create_undef_temps locals)

private theorem matched (n : Input) (le : temp_env) (arg : PTree.get (tempId 0) le =
    some (intValue .s64 n.val)) : IntegerMatches (bindings n) le := by
  intro i k x h
  unfold bindings at h
  split at h <;> try contradiction
  rename_i he
  cases he
  cases Option.some.inj h
  exact arg

abbrev charge := withExtras oneStepCosts ctx.store
abbrev enterCost := withExtras (callCosts Heap.allocationCost) ctx.store
abbrev exitCost := withExtras (callCosts CResource.zero) ctx.store
abbrev sequenceCosts := sequenceCost (required rules) charge
abbrev totalCost := sequenceCosts enterCost (sequenceCosts charge (sequenceCosts charge exitCost))

private theorem tick (n : Input) : Tick (required rules) charge (size n) := by
  intro s t same
  have h := standard_tick (size n) s t same
  exact ⟨h.1,h.2.1,Nat.zero_le _,trivial⟩

def result (n : Input) := intValue .u16 (convertInt .u16 n.val)

def finalTemps (n : Input) (b : block) :=
  PTree.set (tempId slots.length) (result n) (PTree.set (tempId 1) (.Vptr b Ptrofs.zero) (startTemps n))

instance (cap : EventLimit) (limit : Nat) : HistoryLaw (guardedStoreHistory limit) observable cap where
  sound _ _ h := by
    change (events _).length ≤ cap.count
    rw [h.silent]
    exact Nat.zero_le _

variable {left right : CExpr (ScopedDraft slots) (CPointerType element.type)}

def bodyAt (writeAt : Heap.Pointer element left) (readAt : Heap.Pointer element right) :=
  statement.Ssequence allocate (.Ssequence (writeAt.storeCode countCode.val)
    (.Ssequence (readAt.readCode (tempId slots.length)) release))

abbrev tested (limit : Nat) := withExtras (testedCosts limit) ctx.store
abbrev bodyCosts (l r : Nat) :=
  sequenceCosts enterCost (sequenceCosts (tested l) (sequenceCosts (tested r) exitCost))

/-- A pair of independently computed pointers into the same allocation.
The write and read must have the same index on this input. -/
theorem runAt {ge : genv} {e : env}
    (malloc : Linked ge e (tempId 3) .EF_malloc [intType .u64] Heap.voidPtr)
    (free : Linked ge e (tempId 4) .EF_free [Heap.voidPtr] .Tvoid)
    (writeAt : Heap.Pointer element left) (readAt : Heap.Pointer element right)
    (n : Input)
    (writeRoot : writeAt.atRoot (bindings n) = fun P => P ptr)
    (readRoot : readAt.atRoot (bindings n) = fun P => P ptr)
    (index : Fin n.val.toNat) {w r : Nat}
    (writePath : Heap.Pointer.EvalIn (bindings n) n.val.toNat 0 writeAt index.val w)
    (readPath : Heap.Pointer.EvalIn (bindings n) n.val.toNat 0 readAt index.val r)
    (m : mem) xi fn k :
    let start := state.State fn (bodyAt writeAt readAt) k e (startTemps n) m
    Total xi ge start fun xs last =>
      (∃ after, last = .State fn .Sskip k e (finalTemps n m.nextblock) after ∧ Heap.Dead after m.nextblock) ∧
      Budget start xs last (14 + writeAt.testsBound + readAt.testsBound) (n.val.toNat * 2 + 8) 0 ∧
      (events xs).length = 0 := by
  intro start
  let h := CHeap.empty Heap.scalarTarget
  let ids : Heap.Blocks := fun _ => m.nextblock
  let contents : Heap.Contents := fun _ _ => none
  let request : CAllocationRequest ScalarDecl := ⟨element,n.val⟩
  let outcome := h.allocate .fresh request (fun _ _ => true)
  obtain ⟨p⟩ := prepared n
  obtain ⟨ref, grant⟩ := outcome.2.exists_of_grant p rfl
  let mapped := Heap.install ids h.nextId m.nextblock
  have addr : mapped ref.id = m.nextblock := by
    unfold mapped Heap.install
    exact ite_eq_left (outcome.2.fresh_generation grant).1
  let dest : Heap.Destination element :=
    ⟨outcome.1,n.val,ref,index,Heap.forget contents h.nextId,mapped⟩
  have checked := countCode.property.2.2
  obtain ⟨range, exactCount⟩ := checked.evaluate n
  let Q : Post := fun _ le after =>
    le = finalTemps n m.nextblock ∧ Heap.Dead after m.nextblock ∧ Extra m after 0
  let rhs : CheckedInteger (ScopedDraft slots) (fun _ : Unit => bindings n) (.fixed .s64)
      (fun _ => n.val) := ⟨count.term, fun _ => count.evaluates n⟩
  let assign := certifyPointerStoreIn (resources := sourceResources) ctx rules writeAt (fun _ => size n) (fun _ => dest)
    rhs (start := fun _ => 0) (tests := fun _ => w) (fun _ => writePath)
  let written := dest.written (convertInt .u16 n.val) (convert_range _ _)
  have selected : Heap.Pointer.EvalIn (bindings n) written.count.toNat 0 readAt written.index.toNat r := by
    simp only [written, Heap.Destination.written, Int.toNat_natCast]
    exact readPath
  have fresh : readAt.Fresh (tempId slots.length) (bindings n) := by
    constructor
    · rw [readRoot]; decide
    intro j kind z found
    unfold bindings at found
    split at found
    · subst j; decide
    · contradiction
  let reload := certifyPointerReadIn (resources := sourceResources) ctx rules (fun _ : Unit => size n) readAt (tempId slots.length) (fun _ => written)
    (bindings := fun _ => bindings n) (start := fun _ => 0) (tests := fun _ => r)
    (fun _ => selected) (fun _ => fresh)
  have execution : Executes (required rules) (bodyCosts writeAt.testsBound readAt.testsBound)
      (size n) xi ge fn k e (startTemps n) m (bodyAt writeAt readAt) Q := by
    apply Executes.seq (tick n) (Heap.allocate_statement (ctx := ctx) (extras := rules)
      (Heap.Realizes.empty ids m) (show Heap.Agrees h contents ids m from Heap.Agrees.empty) outcome.2 grant malloc
      checked.type_correct range (exactCount
        (IntegerBindings.restrict (matched n (startTemps n) (PTree.gss _ _ _)) slots)))
    rintro _ le₁ acquired ⟨rfl,rfl,world,agree,_,other,_⟩
    have init : IntegerMatches (bindings n)
        (PTree.set (tempId 1) (.Vptr (mapped ref.id) Ptrofs.zero) (startTemps n)) :=
      matched n _ ((PTree.gso _ _ (show tempId 0 ≠ tempId 1 by decide)).trans (PTree.gss _ _ _))
    have base : writeAt.atRoot (bindings n) (fun r => PTree.get (tempId r.toNat)
        (PTree.set (tempId 1) (.Vptr (mapped ref.id) Ptrofs.zero) (startTemps n)) =
        some (Heap.ptrValue element (mapped ref.id) 0)) := by
      rw [writeRoot]; exact PTree.gss _ _ _
    apply Executes.seq (tick n) (assign.execute () xi ge fn _ e _ acquired
      ⟨⟨world,init,base⟩,agree⟩)
    rintro _ le₂ changed ⟨rfl,rfl,stored,still,updated,_⟩
    have kept := still.world
    rw [writeRoot.trans readRoot.symm] at base
    apply Executes.seq (tick n) (reload.execute ((),mapped) xi ge fn _ e _ changed
      ⟨⟨kept,init,base⟩,updated⟩)
    rintro _ le₃ same ⟨rfl,rfl,rfl,_⟩
    have bound : PTree.get (tempId 1)
        (PTree.set (tempId slots.length) (result n)
          (PTree.set (tempId 1) (.Vptr (mapped ref.id) Ptrofs.zero) (startTemps n))) =
        some (.Vptr (mapped ref.id) Ptrofs.zero) :=
      (PTree.gso _ _ (show tempId 1 ≠ tempId slots.length by decide)).trans (PTree.gss _ _ _)
    apply Total.weaken (releasedCode.property dest.ref kept updated free bound)
    rintro xs last ⟨⟨le, after, eq, _, rfl, _, _, gone, zero, _⟩, cost⟩
    refine ⟨⟨_, _, eq, ?_, ?_, Heap.no_retained other (Extra.store stored) zero gone⟩, cost⟩
    · rw [← addr]; rfl
    · rw [← addr]; exact gone
  apply Total.weaken execution
  rintro xs last ⟨⟨le, after, eq, temps, gone, zero⟩, time, space, quiet, _⟩
  refine ⟨⟨after, by rw [eq, temps], gone⟩,
    ⟨?_, ?_, by rw [eq]; exact zero⟩, Nat.eq_zero_of_le_zero quiet⟩
  · change xs.length ≤ 1 + (3 + (1 + (1 + ((writeAt.testsBound + 1) +
      (1 + (1 + ((readAt.testsBound + 1) + (1 + 3)))))))) at time
    omega
  have peak := space.space
  change ∀ x ∈ xs, Extra (memoryOf start) (memoryOf x.2)
    (max 0 (0 + max (size n + 8) (size n + 8 + max 0 (0 + max 0 0)))) at peak
  simpa [size_eq] using peak

/-- All positive signed 64-bit counts. Allocate n unsigned shorts, store
n through the pointer with the target conversion, read it back and free.
The same instruction sequence is used throughout the input domain. -/
theorem run {ge : genv} {e : env}
    (malloc : Linked ge e (tempId 3) .EF_malloc [intType .u64] Heap.voidPtr)
    (free : Linked ge e (tempId 4) .EF_free [Heap.voidPtr] .Tvoid)
    (n : Input) (m : mem) xi fn k :
    let start := state.State fn body k e (startTemps n) m
    Total xi ge start fun xs last =>
      (∃ after, last = .State fn .Sskip k e (finalTemps n m.nextblock) after ∧ Heap.Dead after m.nextblock) ∧
      Budget start xs last 14 (n.val.toNat * 2 + 8) 0 ∧ (events xs).length = 0 := by
  let i : Fin n.val.toNat := ⟨0, by omega⟩
  exact runAt malloc free (.var ptr) (.var ptr) n rfl rfl i
    (.var (Nat.zero_le _)) (.var (Nat.zero_le _)) m xi fn k

end Examples.NativeHeap
