import Examples.SourcePackedCall
import LeanC.Native.PackedCall

namespace Examples.PackedCall
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel
open LeanC.Native LeanC.Native.Aggregate LeanC.Native.Resource
open Examples.NativeComposite Examples.NativeUpdates Examples.MemberCall
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def size (_ : Input) := 80
def direct := writeReady.storeReload size .nil plain
def delivered := update.storeReload size .nil checked

def targetBlock := (IntegerCall.initial negate (tempId (slots.length+1)) selectedField.layouts).nextblock
def assignment := update.assign size .nil (fun _ => targetBlock)

theorem costs (n : Nat) :
    assignment.steps.val n = 10 ∧ assignment.space.peak.val n = 1 ∧
      assignment.space.retained.val n = 0 := ⟨rfl,rfl,rfl⟩

/-- The low five bits hold the converted result. The rest of the
two-byte carrier at offset ten keeps its prior contents. -/
theorem run (i : Input) :
    let slice := FieldRead.sliceRead .u16 5
    let next := Packed.replace 0 5 (carrierBefore i) (-low i)
    ∃ ge e le m,
      Mem.load (readChunk slice) m targetBlock (zOfInt 10) =
        some (carrier slice (carrierBefore i)) ∧
      ∀ (xi : ExternalCalls) (fn : function) (k : cont),
        let beginAt := state.State fn delivered.val k e le m
        Total xi ge beginAt fun xs last =>
          (∃ prepared after output,
            Mem.unchanged_on (fun b _ => Mem.valid_block m b) m prepared ∧
            Mem.store (readChunk slice) prepared targetBlock (zOfInt 10) (carrier slice next) = some after ∧
            Mem.load (readChunk slice) after targetBlock (zOfInt 10) = some (carrier slice next) ∧
            last = .State fn .Sskip k e output after ∧
            (PTree.get (tempId slots.length) output).bind (readBack (resultOfRead slice)) = some (answer i)) ∧
          Budget beginAt xs last 13 1 0 ∧ events xs = E0 := by
  intro slice next
  have effect := update.updates size .nil
  obtain ⟨_,ge,e,le,m,pre⟩ := (effect.coveredAt (.same (selectedField.sameCarrier selectedField))).initialized i
  refine ⟨ge,e,le,m,(effect.before _ _ _ _ _ _ pre.1).loaded,?_⟩
  intro xi fn k beginAt
  have run := effect.read_result (.same (selectedField.sameCarrier selectedField)) checked (update.reload checked.second)
  apply Total.weaken (run i xi ge fn k e le m pre)
  rintro xs last ⟨⟨out,after,eq,quiet,⟨prepared,same,store⟩,_,live,back⟩,time,space,_⟩
  refine ⟨⟨prepared,_,out,same,store,live.loaded,eq,?_⟩,⟨time,space.space,space.exit⟩,quiet⟩
  rw [← answer_eq]
  exact back

namespace Overlap

def loadAfter := (store.updates size .nil).read (.same shared) reading
def writeAfter := (store.updates size .nil).write (.same shared) arg both

def target := (IntegerCall.initial negate (tempId (slots.length+1)) dst.layouts).nextblock

/-- Both continuations start from the same entry. The two assignments
can use distinct field selectors while accessing exactly the same bytes. -/
theorem executes (i : Input) :
    let unit := FieldRead.sliceRead .u16 5
    let view := FieldRead.sliceRead .s16 3
    ∃ ge e le m,
      Mem.load (readChunk unit) m target (zOfInt 0) = some (carrier unit (carrierBefore i)) ∧
      ∀ (xi : ExternalCalls) (fn : function) (k : cont),
        let readStart := state.State fn loadAfter.val k e le m
        let writeStart := state.State fn writeAfter.val k e le m
        (Total xi ge readStart fun xs last =>
          (∃ after out, last = .State fn .Sskip k e out after ∧
            Mem.load (readChunk view) after target (zOfInt 0) = some (carrier view (intermediate i)) ∧
            (PTree.get (tempId slots.length) out).bind (readBack (resultOfRead view)) = some (observed i)) ∧
          Budget readStart xs last 13 1 0 ∧ events xs = E0) ∧
        (Total xi ge writeStart fun xs last =>
          (∃ prepared changed after out, last = .State fn .Sskip k e out after ∧
            Mem.unchanged_on (fun b _ => Mem.valid_block m b) m prepared ∧
            Mem.store (readChunk unit) prepared target (zOfInt 0) (carrier unit (intermediate i)) = some changed ∧
            Mem.store (readChunk view) changed target (zOfInt 0) (carrier view (final i)) = some after ∧
            Mem.load (readChunk view) after target (zOfInt 0) = some (carrier view (final i)) ∧
            IntegerMatches ((bindings i).inScope slots) out) ∧
          Budget writeStart xs last 13 1 0 ∧ events xs = E0) := by
  intro unit view
  have h := store.updates size .nil
  obtain ⟨_,ge,e,le,m,pre⟩ := (h.coveredAt (.same shared)).initialized i
  refine ⟨ge,e,le,m,(h.before _ _ _ _ _ _ pre.1).loaded,?_⟩
  intro xi fn k readStart writeStart
  constructor
  · have run := h.read_result (.same shared) reading readReady
    apply Total.weaken (run i xi ge fn k e le m pre)
    rintro xs last ⟨⟨_,_,done,quiet,_,_,live,back⟩,time,space,_⟩
    exact ⟨⟨_,_,done,live.loaded,back⟩,⟨time,space.space,space.exit⟩,quiet⟩
  · have run := h.write_result (.same shared) arg both
    apply Total.weaken (run i xi ge fn k e le m pre)
    rintro xs last ⟨⟨_,_,done,quiet,temps,⟨_,_,same,a,b⟩,live,_⟩,time,space,_⟩
    exact ⟨⟨_,_,_,_,done,same,a,b,live.loaded,temps⟩,⟨time,space.space,space.exit⟩,quiet⟩

def bothCalls := throughCall.deliver size .nil
def repeated := twice.deliver size .nil

/-- Both callee frames are released. The identity call contributes the
new low bits, preserving the bits just set by the first assignment. -/
theorem two_calls (i : Input) :
    let view := FieldRead.sliceRead .s16 3
    ∃ ge e le m,
      Mem.load (readChunk view) m (throughCall.blocks i) (zOfInt 0) =
        some (carrier view (carrierBefore i)) ∧
      ∀ (xi : ExternalCalls) (fn : function) (k : cont),
        let start := state.State fn bothCalls.val k e le m
        Total xi ge start fun xs last =>
          (∃ after out, last = .State fn .Sskip k e out after ∧
            Mem.load (readChunk view) after (throughCall.blocks i) (zOfInt 0) =
              some (carrier view (final i)) ∧
            IntegerMatches ((bindings i).inScope slots) out) ∧
          Budget start xs last 22 8 0 ∧ events xs = E0 := by
  intro view
  have h := throughCall.ready size .nil (by exact standard_tick) (by intro _ _ _ _ ok; exact ok)
  obtain ⟨_,ge,e,le,m,pre⟩ := (h.coveredAt (.same shared)).initialized i
  refine ⟨ge,e,le,m,(h.before _ _ _ _ _ _ pre.1).loaded,?_⟩
  intro xi fn k start
  have run := throughCall.implements size .nil
  apply Total.weaken (run i xi ge fn k e le m pre)
  rintro xs last ⟨⟨_,_,_,_,_,done,_,_,_,_,live,_,temps⟩,quiet,bounds,_⟩
  exact ⟨⟨_,_,done,live.loaded,temps⟩,bounds,quiet⟩

namespace Consume

def twiceNegated := reused.deliver size .nil
def widened := distinct.deliver size .nil
def fromDirect := plainRead.afterUpdate size .nil direct
def bounded := constant.deliver size .nil

theorem same_code : bounded.val = twiceNegated.val := rfl

/-- Specialize the library's delivery proof, including input coverage.
The result temporary holds the negation of the converted three-bit read. -/
theorem all_inputs (i : Input) :
    let view := FieldRead.sliceRead .s16 3
    ∃ ge e le m,
      Mem.load (readChunk view) m (reused.blocks i) (zOfInt 0) =
        some (carrier view (carrierBefore i)) ∧
      ∀ (xi : ExternalCalls) (fn : function) (k : cont),
        let start := state.State fn twiceNegated.val k e le m
        Total xi ge start fun xs last =>
          (∃ after out, last = .State fn .Sskip k e out after ∧
            Mem.load (readChunk view) after (reused.blocks i) (zOfInt 0) =
              some (carrier view (intermediate i)) ∧
            HoldsInt out (tempId slots.length) .s32 (converted i) ∧
            IntegerMatches ((bindings i).inScope slots) out) ∧
          Budget start xs last 19 1 0 ∧ events xs = E0 := by
  intro view
  obtain ⟨_,ge,e,le,m,entry⟩ := twiceNegated.property.1.initialized i
  have old : dst.Writable (carrierBefore i) ge e m (reused.blocks i) := entry.1.1.2
  refine ⟨ge,e,le,m,(shared.writable old).loaded,?_⟩
  intro xi fn k start
  apply Total.weaken (twiceNegated.property.2.2.2 i xi ge fn k e le m entry)
  rintro xs last ⟨⟨_,_,_,_,done,_,_,_,_,_,_,live,kept,held⟩,quiet,budget,_⟩
  exact ⟨⟨_,_,done,live.loaded,held,kept⟩,budget,quiet⟩

end Consume

namespace Bytes

def widerRead := readWord.deliver size .nil
def smallerRead := readPart.deliver size .nil

/-- Both preexisting bytes are determined by the input. Only the
untouched byte is required by the second view on entry. -/
theorem all_inputs (i : Input) :
    let partView := FieldRead.sliceRead .s8 3
    let wideView := FieldRead.sliceRead .u16 16
    let b := readWord.blocks i
    ∃ ge e le m,
      Mem.load (readChunk partView) m b (zOfInt 1) = some (carrier partView (upper i)) ∧
      Packed.ByteAt m b 0 (Packed.byteAt (carrierBefore i) 0) ∧
      ∀ (xi : ExternalCalls) (fn : function) (k : cont),
        let s := state.State fn widerRead.val k e le m
        Total xi ge s fun xs last =>
          (∃ after out, last = .State fn .Sskip k e out after ∧
            Mem.load (readChunk partView) after b (zOfInt 1) = some (carrier partView (changed i)) ∧
            Mem.load (readChunk wideView) after b (zOfInt 0) =
              some (carrier wideView (carrierBefore i % 256 + 256 * changed i)) ∧
            HoldsInt out (tempId slots.length) .u64 (carrierBefore i % 256 + 256 * changed i) ∧
            IntegerMatches ((bindings i).inScope slots) out) ∧
          Budget s xs last 19 8 0 ∧ events xs = E0 := by
  intro partView wideView b
  obtain ⟨_,ge,e,le,m,entry⟩ := widerRead.property.1.initialized i
  have first : high.Writable (upper i) ge e m b := entry.1.1.2
  have outside := (entry.2.2 wider).2 0 (by decide) (by decide)
  unfold joined at outside
  rw [FieldAccess.merge_byte _ _ _ (by decide),ite_eq_right (by decide)] at outside
  refine ⟨ge,e,le,m,first.loaded,outside,?_⟩
  intro xi fn k s
  apply Total.weaken (widerRead.property.2.2.2 i xi ge fn k e le m entry)
  rintro xs last ⟨⟨_,_,_,_,done,_,_,_,_,_,left,right,kept,held⟩,quiet,budget,_⟩
  have ok : 0 ≤ joined i ∧ joined i < 65536 := mixed.ranges put.initialized i
  have fits : InRange .u64 (joined i) := by
    change 0 ≤ joined i ∧ joined i < 18446744073709551616
    omega
  change HoldsInt _ _ .u64 (convertInt .u64 (wordValue i)) at held
  rw [word_value,convert_preserves fits] at held
  rw [← (byte_values i).1]
  exact ⟨⟨_,_,done,left.loaded,right.loaded,held,kept⟩,budget,quiet⟩

end Bytes


end Overlap

namespace Separate

variable (old : Input → Fin 65536)

def delivered := (read old).deliver size .nil
def bounded := (constant old).deliver size .nil
def fromPlain := (afterDirect old).afterUpdate size .nil
  (selectedField.prepareUpdate (limited 21 1 5) carrierBefore update.initialized rhs)
def load := (start.updates size .nil).read (words old) plainRead
def write := (start.updates size .nil).write (words old) rhs plainWrite
def twoStores := (both old).deliver size .nil

theorem same_code : (bounded old).val = (delivered old).val := rfl

/-- Both loads refer to the same allocated block. The second call
receives the low five bits of the independent word at offset two. -/
theorem all_inputs (i : Input) :
    let view := FieldRead.sliceRead .u16 5
    let b := (read old).blocks i
    ∃ ge e le m,
      Mem.load (readChunk view) m b (zOfInt 10) = some (carrier view (carrierBefore i)) ∧
      Mem.load (readChunk view) m b (zOfInt 2) = some (carrier view (prior old i)) ∧
      ∀ (xi : ExternalCalls) (fn : function) (k : cont),
        let s := state.State fn (delivered old).val k e le m
        Total xi ge s fun xs last =>
          (∃ after out, last = .State fn .Sskip k e out after ∧
            Mem.load (readChunk view) after b (zOfInt 10) = some (carrier view (changed i)) ∧
            Mem.load (readChunk view) after b (zOfInt 2) = some (carrier view (prior old i)) ∧
            HoldsInt out (tempId slots.length) .s32 (-convertInt .u8 (prior old i % 32)) ∧
            IntegerMatches ((bindings i).inScope slots) out) ∧
          Budget s xs last 19 1 0 ∧ events xs = E0 := by
  intro view b
  obtain ⟨_,ge,e,le,m,entry⟩ := (delivered old).property.1.initialized i
  have first : selectedField.Writable (carrierBefore i) ge e m b := entry.1.1.2
  refine ⟨ge,e,le,m,first.loaded,(entry.2.1 apart).loaded,?_⟩
  intro xi fn k s
  apply Total.weaken ((delivered old).property.2.2.2 i xi ge fn k e le m entry)
  rintro xs last ⟨⟨_,_,_,_,done,_,_,_,_,_,left,right,kept,held⟩,quiet,budget,_⟩
  rw [← value old i]
  exact ⟨⟨_,_,done,left.loaded,right.loaded,held,kept⟩,budget,quiet⟩

/-- The second store obtains its initial high bits from offset two.
It preserves the first result at offset ten across its own call. -/
theorem both_words (i : Input) :
    let view := FieldRead.sliceRead .u16 5
    let b := (both old).blocks i
    ∃ ge e le m,
      Mem.load (readChunk view) m b (zOfInt 10) = some (carrier view (carrierBefore i)) ∧
      Mem.load (readChunk view) m b (zOfInt 2) = some (carrier view (prior old i)) ∧
      ∀ (xi : ExternalCalls) (fn : function) (k : cont),
        let s := state.State fn (twoStores old).val k e le m
        Total xi ge s fun xs last =>
          (∃ after out, last = .State fn .Sskip k e out after ∧
            Mem.load (readChunk view) after b (zOfInt 10) = some (carrier view (changed i)) ∧
            Mem.load (readChunk view) after b (zOfInt 2) =
              some (carrier view (Packed.replace 0 5 (prior old i) (-low i))) ∧
            IntegerMatches ((bindings i).inScope slots) out) ∧
          Budget s xs last 22 1 0 ∧ events xs = E0 := by
  intro view b
  obtain ⟨_,ge,e,le,m,entry⟩ := (twoStores old).property.2.1.initialized i
  have first : selectedField.Writable (carrierBefore i) ge e m b := entry.1.1.2
  refine ⟨ge,e,le,m,first.loaded,(entry.2.1 apart).loaded,?_⟩
  intro xi fn k s
  have run := (both old).implements size .nil
  apply Total.weaken (run i xi ge fn k e le m entry)
  rintro xs last ⟨⟨_,_,_,_,_,done,_,_,_,_,left,right,temps⟩,quiet,bounds,_⟩
  exact ⟨⟨_,_,done,(right apart).loaded,left.loaded,temps⟩,bounds,quiet⟩

end Separate

end Examples.PackedCall
