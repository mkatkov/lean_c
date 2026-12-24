import LeanC.Native.Record
import Tests.TestRecordSetup

namespace LeanC.Native.TestRecord
open LeanC.Native.Resource LeanC.Native.Heap LeanC.Clight.IntegerModel LeanC.LibcScan
open LeanC.ConsumeRecord
open Tests.ArgumentBinding Tests.ConsumeRecord
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- The arm is priced at the chosen extent. The scan is evaluated at
the same size. This projection bounds all paths, including early exits. -/
theorem native_cost (n : Nat) :
    (Record.bounds n |>.get .head : StepCost).val n = 12*n+44 ∧
    (Record.bounds n |>.get (.tail .head) : Storage) = CResource.zero := by
  change 1 + (6*n+9 + (1 + (1 + (n*6+32)))) = _ ∧ _
  exact ⟨by omega,rfl⟩

theorem linear :
    costInClass (axis := .time) StepCost (TimeComplexity_poly 1)
      ⟨fun n => (Record.bounds n |>.get .head : StepCost).val n⟩ := by
  refine ⟨56,0,fun n _ => ?_⟩
  change (Record.bounds n |>.get .head : StepCost).val n ≤ 56 * max (n^1) 1
  rw [(native_cost n).1,Nat.pow_one]
  omega

def inputs (ids : Blocks) (start n : Nat) (c : Int) : temp_env :=
  PTree.set (tempId 3) (intValue .u64 n)
    (PTree.set (tempId 0) (ptrValue LibcBuffer.byte (ids original.id) start)
      (PTree.set (tempId 2) (intValue .s32 c) (create_undef_temps [])))

variable (ge : genv) (xi : ExternalCalls) (fn : function) (k : cont) (e : env)
    {ids : Blocks} {m : mem} {start n len : Nat} {xs : Bytes n}
    {c a b d : Int} {final : Contents}

def observed (ids : Blocks) (m : mem) (start n : Nat) (c : Int)
    (len : Nat) (a b d : Int) :=
  Executes standard (StatementCost.cost (12*n+44)) n xi ge fn k e
    (inputs ids start n c) m Record.code (fun tr out after =>
      tr = E0 ∧ PTree.get (tempId 5) out = some (intValue .u64 len) ∧
      Heap.Initialized ids after original (0 : Fin 3) a ∧
      Heap.Initialized ids after original (1 : Fin 3) b ∧
      Heap.Initialized ids after original (2 : Fin 3) d ∧
      (len = n → after = m))

/-- A returned length equal to the original extent can only come from
a miss. The lowering then promises equality of the complete memories. -/
theorem check {ctx : ScopedDraft LibcBuffer.scope} (paid : RecordSetup.Admitted ctx n)
    (live : Realizes heap ids m) (known : Agrees heap data ids m)
    (s : LibcDifference.Slice data original start xs) (arg : InRange .s32 c)
    (expected : ConsumeRecord.Post data original start xs c len final)
    (first : final original.id 0 = some a) (second : final original.id 1 = some b)
    (third : final original.id 2 = some d) :
    observed ge xi fn k e ids m start n c len a b d := by
  have exec := Record.run (ge := ge) (xi := xi) (fn := fn) (k := k) (e := e)
    (le := inputs ids start n c) paid valid s arg live known rfl rfl rfl
  have priced := StatementCost.reprice (N := n) (u := ⟨fun _ => 12*n+44⟩)
    (t := (Record.bounds n).get .head) exec (Nat.le_of_eq (native_cost n).1)
  apply Total.weaken priced
  rintro _ _ ⟨⟨out,after,rfl,silent,_,_,unchanged,y,agree,run,answer⟩,bound⟩
  have got := ((runs_iff paid.loops _).mp run).2.1
  have eq := got.unique expected
  have bytes : Agrees heap final ids after := eq.2 ▸ agree
  refine ⟨⟨out,after,rfl,silent,?_,bytes original (0 : Fin 3) first,
    bytes original (1 : Fin 3) second,bytes original (2 : Fin 3) third,?_⟩,bound⟩
  · rw [← eq.1]
    exact answer
  · intro same
    apply unchanged
    rw [expected.count_eq] at same
    cases found : memchr xs c with
    | none => rfl
    | some i =>
      rw [found] at same
      change ConsumeRecord.remaining i = n at same
      have := partition i
      omega

/-- The signed argument is converted to an unsigned byte before the
comparison. This negative input selects the same first delimiter. -/
theorem converted : ConsumeRecord.Post data original 0 allBytes (-249) 2 compacted :=
  hit valid entire (i := 0) (by decide +kernel) (mid := shifted) rfl rfl

/-- One realized allocation and one Clight statement cover overlap,
signed conversion, repeated delimiters, a last-byte hit, a nonzero
base, a miss and an empty slice. -/
theorem cases (initial : mem) :
    ∃ ids m, Realizes heap ids m ∧ Agrees heap data ids m ∧
      observed ge xi fn k e ids m 0 3 7 2 3 3 0 ∧
      observed ge xi fn k e ids m 0 3 (-249) 2 3 3 0 ∧
      observed ge xi fn k e ids m 0 3 3 1 3 0 0 ∧
      observed ge xi fn k e ids m 0 2 3 0 0 0 3 ∧
      observed ge xi fn k e ids m 1 2 3 1 7 3 0 ∧
      observed ge xi fn k e ids m 0 3 42 3 7 3 3 ∧
      observed ge xi fn k e ids m 3 0 7 0 7 3 3 := by
  obtain ⟨m,live,known⟩ := (contents_iff (Genv.to_senv ge.genv_genv) initial).mp valid
  have admission := Tests.RecordSetup.linearAdmitted
  exact ⟨frameBlock initial.nextblock,m,live,known,
    check _ _ _ _ _ (admission _) live known entire (by decide) prefixRemoved bytes.1 bytes.2.1 bytes.2.2.1,
    check _ _ _ _ _ (admission _) live known entire (by decide) converted bytes.1 bytes.2.1 bytes.2.2.1,
    check _ _ _ _ _ (admission _) live known entire (by decide)
      (hit valid entire (i := 1) (by decide +kernel) rfl rfl) rfl rfl rfl,
    check _ _ _ _ _ (admission _) live known frontSlice (by decide) endsAtMatch.1
      endsAtMatch.2.1 endsAtMatch.2.2.1 endsAtMatch.2.2.2,
    check _ _ _ _ _ (admission _) live known backSlice (by decide) subSlice.1
      subSlice.2.1 subSlice.2.2.1 subSlice.2.2.2,
    check _ _ _ _ _ (admission _) live known entire (by decide) absent rfl rfl rfl,
    check _ _ _ _ _ (admission _) live known emptySlice (by decide) Tests.ConsumeRecord.empty rfl rfl rfl⟩

end LeanC.Native.TestRecord
