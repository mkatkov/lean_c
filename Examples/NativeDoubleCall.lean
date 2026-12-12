import Examples.SourceDoubleCall
import LeanC.Native.DoubleCallStore

open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource LeanC.Native.Aggregate
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace Examples.DoubleCall
open Examples.NativeHeap Examples.NativeOffset Examples.HeapCall

def zeroSum := (sum.covered size .nil).deliver
def sameCallee := (shared.covered size .nil).deliver
def delivered := store.storeReload size .nil both

theorem costs (n : Nat) :
    let a := sum.assign size .nil
    let b := store.assign size .nil (fun _ => store.blocks)
    a.time.val n = 13 ∧ b.time.val n = 19 ∧ a.cells.val n = 1 ∧ b.cells.val n = 1 ∧
      a.steps.val n = 19 ∧ b.steps.val n = 19 ∧
      b.space.peak.val n = 8 ∧ b.space.retained.val n = 0 :=
  ⟨rfl,rfl,rfl,rfl,rfl,rfl,rfl,rfl⟩

/-- The value is n, the displacement is -n. Using the second result for
the store would generally produce the wrong low sixteen bits. -/
theorem run (i : Input) :
    let ids := store.blocks
    let result := convertInt .u16 i.val
    ∃ ge e le m,
      past.Ready ((bindings i).inScope slots) ids (handle i) 0 le m ∧
      ∀ (xi : ExternalCalls) (fn : function) (k : cont),
        let beginAt := state.State fn delivered.val k e le m
        Total xi ge beginAt fun xs last =>
          (∃ prepared written after output,
            Mem.unchanged_on (fun b _ => Mem.valid_block m b) m prepared ∧
            Heap.Store ids prepared (handle i) (first i) result written ∧
            Mem.unchanged_on (fun b _ => Mem.valid_block written b) written after ∧
            Heap.Initialized ids after (handle i) (first i) result ∧
            last = .State fn .Sskip k e output after ∧
            (PTree.get (tempId slots.length) output).bind (readBack element.kind) = some result) ∧
          Budget beginAt xs last 31 8 0 ∧ events xs = E0 := by
  intro ids result
  obtain ⟨_,ge,e,le,m,pre⟩ := delivered.property.2.1.initialized i
  refine ⟨ge,e,le,m,pre.2.2.1,?_⟩
  intro xi fn k beginAt
  apply Total.weaken (delivered.property.2.2.2.2.2 i xi ge fn k e le m pre)
  rintro xs last ⟨⟨out,after,eq,t,u,mid,written,tr,put,read⟩,time,space,_⟩
  obtain ⟨_,_,_,prepared,rfl,⟨rfl,same,_⟩,rfl,_,stored,_,agree,_⟩ := put
  obtain ⟨_,_,_,_,rfl,⟨⟨rfl,preserved,_⟩,_⟩,rfl,rfl,_,got,_⟩ := read
  have initialized := (agree.unchanged preserved) (handle i) (first i) (saved i)
  exact ⟨⟨prepared,written,_,out,same,stored,preserved,initialized,eq,got⟩,
    ⟨time,space.space,space.exit⟩,tr⟩

end Examples.DoubleCall
