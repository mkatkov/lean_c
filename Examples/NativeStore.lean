import Examples.SourceStore
import Examples.NativeUpdates
import LeanC.Native.StoreReload

open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource LeanC.Native.Aggregate
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace Examples.MemberStore
open Examples.NativeComposite Examples.NativeUpdates
open Examples.NativeResources (EventLimit observable)

def delivered := ready.storeReload both (fun _ => 0) .nil

abbrev quiet := CContext.setResource limits (EventLimit.mk 0)
abbrev rules : Rules quiet.rs := .cons observable .nil

theorem monitored : selected.PreparedStore quiet narrow :=
  selected.prepareStore quiet narrow (ready.resources.transfer rfl)

theorem together : Pair quiet := both.transfer rfl

private theorem tick (n : Nat) : Tick (required rules) (withExtras oneStepCosts quiet.store) n := by
  intro s t same
  have h := standard_tick n s t same
  exact ⟨h.1,h.2.1,Nat.zero_le _,trivial⟩

def checkedPair := monitored.storeReload together (fun _ => 0) rules (tick := tick)

theorem same_code : checkedPair.val = delivered.val := rfl

/-- For each U64 input the actual write and reload begin in a fresh
frame. The load returns the narrowed byte, including for inputs larger than 255. -/
theorem run (i : Input) (initial : mem) :
    ∃ e m, ∀ (xi : ExternalCalls) (fn : function) (k : cont),
      let start := state.State fn checkedPair.val k e (temps i) m
      let z := convertInt .u8 i.2.val
      Total xi selected.globals start fun xs last =>
        (∃ after, Mem.store .Mint8unsigned m initial.nextblock (zOfInt 8) (intValue .u8 z) =
          some after ∧ last = .State fn .Sskip k e
            (PTree.set (tempId slots.length) (intValue .u8 z) (temps i)) after) ∧
        Budget start xs last 4 0 0 ∧ (events xs).length = 0 := by
  obtain ⟨e,m,writable⟩ := selected.fresh_writable initial
  refine ⟨e,m,?_⟩
  intro xi fn k start z
  let proof := monitored.storeReload together (fun _ => 0) rules initial tick
  apply Total.weaken (proof.property.2.2.2.2.2 i xi _ fn k e (temps i) m ⟨matched i,writable⟩)
  rintro xs last ⟨⟨_,after,eq,t,u,mid,changed,_,write,read⟩,time,space,quiet,_⟩
  obtain ⟨_,rfl,_,_,off,place,stored,_⟩ := write
  obtain ⟨_,rfl,_,_,got,_⟩ := read
  cases Option.some.inj (place.symm.trans offset)
  have same : (ScalarDecl.integer (.fixed .u8)).stored (convertInt .u8 i.2.val) = z :=
    convert_preserves (convert_range _ _)
  refine ⟨⟨after,?_,?_⟩,⟨time,space.space,space.exit⟩,Nat.eq_zero_of_le_zero quiet⟩
  · rw [← same]
    exact stored
  · rw [eq,got,← same]
    rfl

end Examples.MemberStore

namespace Examples.FloatStore

def delivered := ready.storeReload both (fun _ => 0) .nil

/-- The selected element starts unknown. There is a compatible state
for every I64 input, including a rounded conversion to binary32. -/
theorem run (i : Input) :
    let ids := frameBlock Mem.empty.nextblock
    ∃ ge e le m,
      path.Ready ((bindings i).inScope slots) ids (handle i) 0 le m ∧
      Heap.Agrees allocation.1 (unknown i) ids m ∧
      ∀ (xi : ExternalCalls) (fn : function) (k : cont),
        let start := state.State fn delivered.val k e le m
        Total xi ge start fun xs last =>
          (∃ after lastTemps, Heap.Store ids m (handle i) (index i) (representation i) after ∧
            last = .State fn .Sskip k e lastTemps after ∧
            (PTree.get (tempId slots.length) lastTemps).bind (readBack element.kind) =
              some (representation i)) ∧
          Budget start xs last 6 0 0 ∧ events xs = E0 := by
  intro ids
  obtain ⟨_,ge,e,le,m,pre⟩ := delivered.property.2.1.initialized i
  refine ⟨ge,e,le,m,pre.1,pre.2,?_⟩
  intro xi fn k start
  apply Total.weaken (delivered.property.2.2.2.2.2 i xi ge fn k e le m pre)
  rintro xs last ⟨⟨out,after,eq,t,u,mid,changed,tr,write,read⟩,time,space,_⟩
  obtain ⟨rfl,_,_,stored,_⟩ := write
  obtain ⟨rfl,rfl,_,got,_⟩ := read
  exact ⟨⟨after,out,stored,eq,got⟩,⟨time,space.space,space.exit⟩,tr⟩

end Examples.FloatStore
