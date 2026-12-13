import Examples.SourceCallStore
import Examples.NativeStore
import Examples.NativeArguments
import LeanC.Native.CallOffset

open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource LeanC.Native.Aggregate
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace Examples.MemberCall
open Examples.NativeComposite Examples.NativeUpdates Examples.MemberStore

def delivered := store.storeReload (fun _ => 64) .nil both

theorem monitored : selected.PreparedCallStore quiet (.integer rhs.term) bindings
    (fun i => i.2.val) negateRef negate :=
  ⟨⟨⟨call.arg.resources.transfer rfl,call.arg.domain,call.arg.defined⟩,
    call.resources.transfer rfl,True.intro⟩,store.resources.transfer rfl⟩

private theorem silent (n : Nat) : Tick (required rules) (withExtras oneStepCosts quiet.store) n := by
  intro s t same
  have h := standard_tick n s t same
  exact ⟨h.1,h.2.1,Nat.zero_le _,trivial⟩

local instance (b : Nat) : Supports (Parameters.frameHistory b) rules quiet.store :=
  inferInstanceAs (Supports (Parameters.frameHistory b) Examples.NativeVolatile.rules
    (Examples.NativeVolatile.ctx 0).store)

def limited := monitored.storeReload (fun _ => 64) rules (both.transfer rfl) silent

theorem same_code : limited.val = delivered.val := rfl

end Examples.MemberCall

namespace Examples.HeapCall
open Examples.NativeHeap Examples.NativeOffset

def rightSide := store.storeReload size .nil both
def pastEnd := (endAddress.covered size .nil).deliver
def start := (backToStart.covered size .nil).deliver
def read := (readFirst.covered size .nil).deliver
def shiftedPair := writeFirst.storeReload size .nil again

theorem target_costs (n : Nat) :
    let ids := fun _ => Heap.Pointer.callBlocks slots negate
    let a := store.assign size .nil ids
    let b := writeFirst.assign size .nil ids
    let c := readFirst.assign size .nil ids
    a.steps.val n = 11 ∧ b.steps.val n = 10 ∧ c.steps.val n = 10 ∧
      b.space.peak.val n = 8 ∧ b.space.retained.val n = 0 :=
  ⟨rfl,rfl,rfl,rfl,rfl⟩


/-- Specialize the delivered theorem to the promised source value. The
two frames are transient. The heap element survives the second call. -/
theorem run (i : Input) :
    let ids := Heap.Pointer.callBlocks slots negate
    let result := convertInt .u16 i.val
    ∃ ge e le m,
      past.Ready ((bindings i).inScope slots) ids (handle i) 0 le m ∧
      ∀ (xi : ExternalCalls) (fn : function) (k : cont),
        let beginAt := state.State fn shiftedPair.val k e le m
        Total xi ge beginAt fun xs last =>
          (∃ prepared written after output,
            Mem.unchanged_on (fun b _ => Mem.valid_block m b) m prepared ∧
            Heap.Store ids prepared (handle i) (first i) result written ∧
            Mem.unchanged_on (fun b _ => Mem.valid_block written b) written after ∧
            Heap.Initialized ids after (handle i) (first i) result ∧
            last = .State fn .Sskip k e output after ∧
            (PTree.get (tempId slots.length) output).bind (readBack element.kind) = some result) ∧
          Budget beginAt xs last 22 8 0 ∧ events xs = E0 := by
  intro ids result
  obtain ⟨_,ge,e,le,m,pre⟩ := shiftedPair.property.2.1.initialized i
  refine ⟨ge,e,le,m,pre.2.1,?_⟩
  intro xi fn k beginAt
  apply Total.weaken (shiftedPair.property.2.2.2.2.2 i xi ge fn k e le m pre)
  rintro xs last ⟨⟨out,after,eq,t,u,mid,written,tr,store,read⟩,time,space,_⟩
  obtain ⟨_,_,_,prepared,rfl,⟨⟨rfl,same,_⟩,_⟩,rfl,_,_,put,_,agree,_⟩ := store
  obtain ⟨_,_,_,_,rfl,⟨⟨rfl,preserved,_⟩,_⟩,rfl,rfl,_,got,_⟩ := read
  have initialized := (agree.unchanged preserved) (handle i) (first i) (readFirst.known i)
  refine ⟨⟨prepared,written,_,out,same,?_,preserved,?_,eq,?_⟩,⟨time,space.space,space.exit⟩,tr⟩
  · rw [show result = element.stored (convertInt .u16 i.val) from (observed i).symm]
    exact put
  · rw [observed] at initialized
    exact initialized
  · rw [show result = element.stored (convertInt .u16 i.val) from (observed i).symm]
    exact got

namespace Consume

def identityCall := read.deliver size .nil
def secondNegation := repeatCall.deliver size .nil
def withCap := allowed.deliver size .nil

theorem same_code : withCap.val = secondNegation.val := rfl

/-- In particular, no initialization of the selected element is required
of the caller. The first store supplies it for both the load and return. -/
theorem all_inputs (i : Input) :
    let ids := repeatCall.ids i
    ∃ ge e le m,
      writeAt.Ready ((bindings i).inScope slots) ids (handle i) 0 le m ∧
      ∀ (xi : ExternalCalls) (fn : function) (k : cont),
        let start := state.State fn secondNegation.val k e le m
        Total xi ge start fun xs last =>
          (∃ after out, last = .State fn .Sskip k e out after ∧
            Heap.Initialized ids after (handle i) (index i) (stored i) ∧
            HoldsInt out (tempId slots.length) .s64 (-stored i)) ∧
          Budget start xs last 21 8 0 ∧ events xs = E0 := by
  intro ids
  obtain ⟨_,ge,e,le,m,entry⟩ := secondNegation.property.1.initialized i
  refine ⟨ge,e,le,m,entry.1.2.1,?_⟩
  intro xi fn k start
  apply Total.weaken (secondNegation.property.2.2.2 i xi ge fn k e le m entry)
  rintro xs last ⟨⟨_,_,_,_,done,_,_,_,_,_,live,_,_,_,_,held⟩,quiet,budget,_⟩
  exact ⟨⟨_,_,done,live,held⟩,budget,quiet⟩

def viaBase := forwardRead.deliver size .nil
def firstElement := aliasOrNeighbor.deliver size .nil

theorem cap_preserves_code : (limited.deliver size .nil).val = firstElement.val := rfl

/-- The second argument may come from a different element. Both values
remain available after the two calls, including when the indices agree. -/
theorem first_result (i : Input) :
    let ids := aliasOrNeighbor.ids i
    ∃ ge e le m,
      writeAt.Ready ((bindings i).inScope slots) ids (handle i) 0 le m ∧
      base.Ready ((bindings i).inScope slots) ids (handle i) 0 le m ∧
      ∀ (xi : ExternalCalls) (fn : function) (k : cont),
        let start := state.State fn firstElement.val k e le m
        Total xi ge start fun xs last =>
          (∃ after out, last = .State fn .Sskip k e out after ∧
            Heap.Initialized ids after (handle i) (index i) (stored i) ∧
            Heap.Initialized ids after (handle i) (first i) (observed i) ∧
            HoldsInt out (tempId slots.length) .s64 (observed i)) ∧
          Budget start xs last 20 8 0 ∧ events xs = E0 := by
  intro ids
  obtain ⟨_,ge,e,le,m,entry⟩ := firstElement.property.1.initialized i
  refine ⟨ge,e,le,m,entry.1.2.1,entry.2.2,?_⟩
  intro xi fn k start
  apply Total.weaken (firstElement.property.2.2.2 i xi ge fn k e le m entry)
  rintro xs last ⟨⟨_,_,_,_,done,_,_,_,_,_,put,got,_,_,_,held⟩,quiet,budget,_⟩
  exact ⟨⟨_,_,done,put,got,held⟩,budget,quiet⟩


end Consume

end Examples.HeapCall

namespace Examples.WriteThrough
open Examples.NativeHeap Examples.NativeOffset

def call := (ready.covered .nil size).deliver
def result := ready.storeReload .nil pair

/-- Adding an observation requirement changes only the admission proof. -/
theorem identical : (((counted_iff 3).mpr (by decide)).covered .nil size).deliver.val = call.val :=
  rfl

theorem return_and_reload (i : Input) :
    ∃ g e le m, ready.entry ready.blocks i Main.noProviders g e le m ∧
      ∀ (xi : ExternalCalls) (f : function) (k : cont),
        let start := state.State f result.val k e le m
        Total xi g start fun xs last =>
          (∃ output after, last = .State f .Sskip k e output after ∧
            Heap.Initialized (ready.blocks i) after (handle i) (index i) (input i) ∧
            (PTree.get (tempId scope.length) output).bind (readBack element.kind) = some (input i) ∧
            (PTree.get (tempId (scope.length+1)) output).bind (readBack element.kind) = some (input i)) ∧
          events xs = E0 ∧ Budget start xs last 10 10 0 := by
  obtain ⟨_,g,e,le,m,entry⟩ := result.property.2.1.initialized i
  refine ⟨g,e,le,m,entry,?_⟩
  intro xi f k start
  apply Total.weaken (ready.run .nil pair i xi g f k e le m entry)
  rintro xs last ⟨⟨_,_,done,effect,_,held,got⟩,silent,budget,_⟩
  exact ⟨⟨_,_,done,effect.initialized,held,got⟩,silent,budget⟩

end Examples.WriteThrough
