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
    call.resources.transfer rfl,(fun _ => True.intro)⟩,store.resources.transfer rfl⟩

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

/-- The source proof determines both linked functions and this statement. -/
def nested := applied.deliver .nil

/-- Exactly the same statement is available under a numeric budget
whenever the complete source construction fits it. -/
theorem delivered_iff (work cells : Nat) :
    (∃ h : Writes (cap work cells), ∃ a : h.Applied sum ref ready.inputs,
      (a.deliver .nil).val = nested.val) ↔ 21 ≤ work ∧ 2 ≤ cells := by
  refine Iff.trans ?_ (nested_iff work cells)
  exact ⟨fun ⟨h,a,_⟩ => ⟨h,a⟩,fun ⟨h,a⟩ => ⟨h,a,rfl⟩⟩

theorem extra_iff (limit : Nat) :
    (∃ h : Writes ((CExpr.constantLimits scope).limiting (applied.prices Examples.CopyIndex.leafCounts)
        Examples.CopyIndex.countLaw ⟨limit⟩), ∃ a : h.Applied sum ref ready.inputs,
      (a.deliver .nil).val = nested.val) ↔ 5 ≤ limit := by
  refine Iff.trans ?_ (observations_iff limit)
  exact ⟨fun ⟨h,a,_⟩ => ⟨h,a⟩,fun ⟨h,a⟩ => ⟨h,a,rfl⟩⟩

open FloatModel

def answer (i : Input) :=
  let v := integerObservation .binary32 (input i)
  (ScalarDecl.floating .binary32).stored (floatRingFormatsFor .x86_64 .sumOp .binary32 .binary32 v v)

/-- The pointer still addresses the converted U16 after the second call.
The result is the stored binary32 sum of the return and the reload. -/
theorem all_inputs (i : Input) (xi : ExternalCalls) :
    let g := globalenv applied.linked
    ∃ le m, applied.entry applied.blocks i xi g empty_env le m ∧
      ∀ (f : function) (k : cont),
        let start := state.State f nested.val k empty_env le m
        Total xi g start fun xs last =>
          (∃ output after, last = .State f .Sskip k empty_env output after ∧
            Heap.Initialized (applied.blocks i) after (handle i) (index i) (input i) ∧
            (PTree.get applied.resultId output).bind (readBack (ScalarDecl.floating .binary32).kind) =
              some (answer i)) ∧ events xs = E0 ∧ Budget start xs last 16 10 0 := by
  intro g
  obtain ⟨le,m,start⟩ := nested.property.2.2.1 i xi
  refine ⟨le,m,start,?_⟩
  intro f k initial
  apply Total.weaken (nested.property.2.2.2 _ i xi g f k _ le m start)
  rintro xs last ⟨⟨_,_,_,done,_,_,live,_,got,_⟩,quiet,budget,_⟩
  exact ⟨⟨_,_,done,live.initialized,got⟩,quiet,budget⟩

namespace Computed

def delivered := applied.deliver .nil

theorem available (work cells : Nat) :
    (∃ h : Writes (cap work cells), ∃ a : h.Applied sum consumer ready.inputs,
      (a.deliver .nil).val = delivered.val) ↔ 34 ≤ work ∧ 2 ≤ cells := by
  refine Iff.trans ?_ (limits work cells)
  exact ⟨fun ⟨h,a,_⟩ => ⟨h,a⟩,fun ⟨h,a⟩ => ⟨h,a,rfl⟩⟩

theorem monitored_iff (limit : Nat) :
    (∃ h : Writes (monitored limit), ∃ a : h.Applied sum consumer ready.inputs,
      (a.deliver .nil).val = delivered.val) ↔ 7 ≤ limit := by
  refine Iff.trans ?_ (observation_limit limit)
  exact ⟨fun ⟨h,a,_⟩ => ⟨h,a⟩,fun ⟨h,a⟩ => ⟨h,a,rfl⟩⟩

/-- Both branches are inspected, including an unreachable shift on a
singleton input. There is one call per source occurrence. -/
theorem sites : CExpr.ComputesScalar.directCalls delivered.val =
    some [ready.symbol,applied.calleeId] :=
  (applied.dispatches .nil applied.blocks standard_tick (fun _ _ _ _ ok => ok)).1

/-- With only the length and the selected root initialized, the
computed expression gives the same heap and sum as the slot example. -/
theorem all_inputs (i : Input) (xi : ExternalCalls) :
    let g := globalenv applied.linked
    ∃ le m, applied.entry applied.blocks i xi g empty_env le m ∧
      ∀ (f : function) (k : cont),
        let start := state.State f delivered.val k empty_env le m
        Total xi g start fun xs last =>
          (∃ output after, last = .State f .Sskip k empty_env output after ∧
            Heap.Initialized (applied.blocks i) after (handle i) (index i) (input i) ∧
            chooseAt.Ready ((bindings i).inScope slots) (applied.blocks i) (handle i) 0 output after ∧
            (PTree.get applied.resultId output).bind (readBack (ScalarDecl.floating .binary32).kind) =
              some (answer i)) ∧ events xs = E0 ∧ Budget start xs last 21 10 0 := by
  intro g
  obtain ⟨le,m,start⟩ := delivered.property.2.2.1 i xi
  refine ⟨le,m,start,?_⟩
  intro f k initial
  apply Total.weaken (delivered.property.2.2.2 _ i xi g f k _ le m start)
  rintro xs last ⟨⟨_,_,_,done,_,_,live,root,got,_⟩,quiet,budget,_⟩
  refine ⟨⟨_,_,done,?_,root,?_⟩,quiet,budget⟩
  · rw [← stored i]
    exact live.initialized
  · unfold answer
    rw [← stored i]
    exact got

namespace Successive
open Examples.HeapCall (first)

def delivered := pair.sequence size .nil

theorem sites :
    CExpr.ComputesScalar.directCalls delivered.val = some [ready.symbol,ready.symbol] ∧
    CExpr.ComputesScalar.directCalls ready.definition.fn_body = some [] :=
  pair.dispatches size .nil standard_tick (fun _ _ _ _ ok => ok)
    (fun _ _ _ _ ok => ok) (fun _ _ _ _ ok => ok)

theorem available (work cells : Nat) :
    (∃ h : Writes (cap work cells), ∃ a : h.ThenWrite base (fun _ => 0) arg handle first,
      (a.sequence size .nil).val = delivered.val) ↔ 29 ≤ work ∧ 2 ≤ cells := by
  refine Iff.trans ?_ (limits work cells)
  exact ⟨fun ⟨h,a,_⟩ => ⟨h,a⟩,fun ⟨h,a⟩ => ⟨h,a,rfl⟩⟩

theorem monitored_iff (limit : Nat) :
    (∃ h : Writes (counted limit), ∃ a : h.ThenWrite base (fun _ => 0) arg handle first,
      (a.sequence size .nil).val = delivered.val) ↔ 6 ≤ limit := by
  refine Iff.trans ?_ (counted_iff limit)
  exact ⟨fun ⟨h,a,_⟩ => ⟨h,a⟩,fun ⟨h,a⟩ => ⟨h,a,rfl⟩⟩

/-- For lengths one and two the first saved result can no longer be
obtained by reloading its destination. Both calls share one function. -/
theorem all_inputs (i : Input) (xi : ExternalCalls) :
    let g := globalenv ready.image
    ∃ le m, pair.entry ready.blocks i xi g empty_env le m ∧
      ∀ (f : function) (k : cont),
        let initial := state.State f delivered.val k empty_env le m
        Total xi g initial fun xs last =>
          (∃ output after, last = .State f .Sskip k empty_env output after ∧
            Heap.Initialized (ready.blocks i) after (handle i) (index i)
              (if i.val ≤ 2 then lastValue i else input i) ∧
            Heap.Initialized (ready.blocks i) after (handle i) (first i) (lastValue i) ∧
            (PTree.get (tempId slots.length) output).bind (readBack element.kind) = some (input i) ∧
            (PTree.get (tempId (slots.length+1)) output).bind (readBack element.kind) = some (lastValue i)) ∧
          events xs = E0 ∧ Budget initial xs last 23 10 0 := by
  intro g
  obtain ⟨le,m,start⟩ := pair.fromImage i xi
  refine ⟨le,m,start,?_⟩
  intro f k initial
  apply Total.weaken (pair.run size .nil i xi g f k _ le m start)
  rintro xs last ⟨⟨_,_,_,done,_,_,left,right,_,_,a,b,_⟩,quiet,budget,_⟩
  rw [remaining i] at left
  rw [stored i] at a
  refine ⟨⟨_,_,done,left,?_,a,?_⟩,quiet,budget⟩
  · rw [← second_value i]
    exact right
  · rw [← second_value i]
    exact b

def combined := applied.deliver .nil

theorem combined_sites :
    CExpr.ComputesScalar.directCalls combined.val =
      some [ready.symbol,ready.symbol,applied.calleeId] :=
  (applied.dispatches .nil applied.blocks standard_tick (fun _ _ _ _ ok => ok)).1

theorem combined_iff (work cells : Nat) :
    (∃ h : Writes (cap work cells), ∃ a : h.Applied sum consumer pair.inputs pair.tail,
      (a.deliver .nil).val = combined.val) ↔ 38 ≤ work ∧ 2 ≤ cells := by
  refine Iff.trans ?_ (nested_iff work cells)
  exact ⟨fun ⟨h,a,_⟩ => ⟨h,a⟩,fun ⟨h,a⟩ => ⟨h,a,rfl⟩⟩

theorem combined_counted (limit : Nat) :
    (∃ h : Writes (monitored limit), ∃ a : h.Applied sum consumer pair.inputs pair.tail,
      (a.deliver .nil).val = combined.val) ↔ 8 ≤ limit := by
  refine Iff.trans ?_ (nested_counted_iff limit)
  exact ⟨fun ⟨h,a,_⟩ => ⟨h,a⟩,fun ⟨h,a⟩ => ⟨h,a,rfl⟩⟩

def combinedAnswer (i : Input) :=
  (ScalarDecl.floating .binary32).stored (floatRingFormatsFor .x86_64 .sumOp .binary32 .binary32
    (integerObservation .binary32 (input i)) (integerObservation .binary32 (lastValue i)))

/-- The consumer receives both saved U16 returns in order. The first
cell can already have the second value when the consumer starts. -/
theorem combined_inputs (i : Input) (xi : ExternalCalls) :
    let g := globalenv applied.linked
    ∃ le m, applied.entry applied.blocks i xi g empty_env le m ∧
      ∀ (f : function) (k : cont),
        let initial := state.State f combined.val k empty_env le m
        Total xi g initial fun xs last =>
          (∃ output after, last = .State f .Sskip k empty_env output after ∧
            Heap.Initialized (applied.blocks i) after (handle i) (index i)
              (if i.val ≤ 2 then lastValue i else input i) ∧
            Heap.Initialized (applied.blocks i) after (handle i) (first i) (lastValue i) ∧
            PTree.get (tempId slots.length) output = some (scalarDatum element.kind (input i)) ∧
            PTree.get (tempId (slots.length+1)) output = some (scalarDatum element.kind (lastValue i)) ∧
            (PTree.get applied.resultId output).bind (readBack (ScalarDecl.floating .binary32).kind) =
              some (combinedAnswer i)) ∧
          events xs = E0 ∧ Budget initial xs last 29 10 0 := by
  intro g
  obtain ⟨le,m,start⟩ := combined.property.2.2.1 i xi
  refine ⟨le,m,start,?_⟩
  intro f k initial
  apply Total.weaken (combined.property.2.2.2 _ i xi g f k _ le m start)
  rintro xs last ⟨⟨_,_,_,done,_,_,live,_,got,a,b,_⟩,quiet,budget,_⟩
  obtain ⟨left,right⟩ := pair.initialized live
  rw [remaining i] at left
  refine ⟨⟨_,_,done,left,?_,?_,?_,?_⟩,quiet,budget⟩
  · rw [← second_value i]
    exact right
  · rw [← stored i]
    exact a
  · rw [← second_value i]
    exact b
  · unfold combinedAnswer
    rw [← stored i,← second_value i]
    exact got

end Successive

end Computed


namespace Effects
open LeanC.CExpr.ComputesScalar
open Examples.CopyIndex (countLaw)

def measure (_ : Data) := 3
/-- The first subcall is also admitted by the local writer.
Both paths share the callee. Only the nested schedule saves the arguments. -/
theorem overlap :
    Heap.WriteThrough.call fn pointer arg = Heap.WriteThrough.invokeAt fn (.var pointer) flag.term.expr ∧
    ∃ (direct : Heap.WriteThrough.Prepared (cap 10 2) fn (.locals pointer arg) array zero before select)
      (nested : mark.Admitted (cap 10 2)),
      let a := (direct.covered .nil measure).deliver.val
      let b := (nested.deliver .nil measure).val
      direct.image = nested.image ∧ directCalls a = some [direct.symbol] ∧
        directCalls b = some [direct.symbol] ∧ a ≠ b := by
  have direct : Heap.WriteThrough.Prepared (cap 10 2) fn (.locals pointer arg) array zero before select :=
    Heap.WriteThrough.prepare _ fn pointer arg array zero admitted.valid (fun i => by
      change 0 ≤ (i.1.val : Int) ∧ (i.1.val : Int) < 65536
      omega)
  have nested : mark.Admitted (cap 10 2) := mark.prepare _ admitted.rootReady admitted.valid
  exact ⟨rfl,direct,nested,rfl,rfl,rfl,fun eq => by cases eq⟩

def delivered := admitted.deliver .nil measure

theorem occurrences :
    exprCalls (Heap.WriteThrough.invokeAt fn address argument) =
      List.replicate 3 (Heap.WriteThrough.site fn) ∧
    directCalls delivered.val = some (List.replicate 3 admitted.symbol) ∧
    directCalls admitted.definition.fn_body = some [] :=
  admitted.occurrences .nil measure

theorem delivery_iff (work cells : Nat) :
    (∃ h : tree.Admitted (cap work cells), (h.deliver .nil measure).val = delivered.val) ↔
      35 ≤ work ∧ 2 ≤ cells := by
  refine Iff.trans ?_ (limits work cells)
  exact ⟨fun ⟨h,_⟩ => h,fun h => ⟨h,rfl⟩⟩

theorem counted_iff (limit : Nat) :
    (∃ h : tree.Admitted ((CExpr.constantLimits scope).limiting
      (Heap.WriteThrough.prices fn Computed.observations) countLaw ⟨limit⟩),
        (h.deliver .nil measure).val = delivered.val) ↔ 12 ≤ limit := by
  refine Iff.trans ?_ (counted limit)
  exact ⟨fun ⟨h,_⟩ => h,fun h => ⟨h,rfl⟩⟩

/-- The left argument writes the selector. The right reads through
the resulting heap, then overwrites the selector with the payload.
The last write uses the saved address for either aliasing case. -/
theorem run (i : Data) :
    let ids := admitted.blocks i
    let g := globalenv admitted.image
    ∃ le m, Heap.Initialized ids m (array i) (source i) (payload i) ∧
      ∀ (xi : ExternalCalls) (f : function) (k : cont),
        let s := state.State f delivered.val k empty_env le m
        Total xi g s fun xs last =>
          (∃ out after, last = .State f .Sskip k empty_env out after ∧
            Heap.Initialized ids after (array i) (zero i) (payload i) ∧
            Heap.Initialized ids after (array i) (dest i) (payload i) ∧
            Heap.Initialized ids after (array i) (source i) (payload i) ∧
            (PTree.get (tempId scope.length) out).bind (observeInt .u16) = some (payload i) ∧
            ∀ j, j < scope.length → PTree.get (tempId j) out = PTree.get (tempId j) le) ∧
          events xs = E0 ∧ Budget s xs last 61 10 0 := by
  intro ids g
  obtain ⟨le,m,entry⟩ := admitted.fromImage i Main.noProviders
  refine ⟨le,m,entry.2.2 (array i) (source i) (ite_eq_left ⟨rfl,rfl⟩),?_⟩
  intro xi f k s
  have start : tree.entry ids i xi g empty_env le m := entry
  apply Total.weaken (admitted.implements .nil measure (f := f) (c := k) (ready := start))
  rintro xs last ⟨⟨out,after,done,res⟩,quiet,budget,_⟩
  obtain ⟨first,second,third⟩ := final_reads i
  refine ⟨⟨out,after,done,res.agree _ _ first,res.agree _ _ second,res.agree _ _ third,?_,res.kept⟩,
    quiet,budget⟩
  exact res.observe

end Effects

end Examples.WriteThrough
