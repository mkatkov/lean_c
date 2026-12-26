import LeanC.Native.Writer
import LeanC.Contract.WriterCost
import Tests.TestByteTransfer

/-! Exercise the callable writer interface at actual call and return
states. All three calls share one realization of the live generations.
The result of each invocation is the next one's input memory. -/
namespace Tests.WriterFrame
open LeanC LeanC.ByteTransfer LeanC.Native LeanC.Native.Heap LeanC.Native.Resource
open LeanC.LibcBuffer (byte)
open LeanC.LibcDifference (Slice)
open Tests.ArgumentBinding Tests.ByteTransfer
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def fn (op : MemoryWriter) := op.lower (MemoryWriter.linearReady op)
theorem checked (op : MemoryWriter) : op.Implements (fn op) := op.lowering (MemoryWriter.linearReady op)

variable (xi : ExternalCalls) (ge : genv) {ids : Blocks} {m : mem}
    {d : CDynamicMemoryBlock heap request} {start n : Nat} {w : Contents}

/-- The witness contains the actual returned pointer as well as a
zero-retention bound. The caller can observe the affected bytes. -/
def invocation (op : MemoryWriter) (p : Plan w d start n) (arg : val) (ids : Blocks)
    (m after : mem) :=
  let root := ptrValue byte (ids d.id) start
  let first := state.Callstate (.Internal (fn op)) [root,arg,intValue .u64 n] .Kstop m
  ∃ steps, starN (step1 xi) ge steps first E0 (.Returnstate root .Kstop after) ∧
    steps ≤ (Writer.ticks op).val n ∧ Extra m after 0 ∧ Writer.effect p ids m after

private theorem witness {op : MemoryWriter} {p : Plan w d start n} {arg : val}
    (proof : Writer.ExecutesCall op (fn op) p arg ids m xi ge) :
    ∃ after, invocation xi ge op p arg ids m after := by
  obtain ⟨log,_,run,⟨v,after,rfl,quiet,rfl,done⟩,budget⟩ := (proof .Kstop rfl).execution
  rw [quiet] at run
  have cap := standard_iff.mp budget
  exact ⟨after,log.length,run,cap.time,cap.exit,done⟩

def copied : Plan right.final other 0 2 :=
  copy other 0 (by decide) (right.final_valid valid) right.final_slice (Or.inl (by decide))

def cleared : Plan copied.final other 2 1 :=
  ByteTransfer.fill copied.final other 2 1 (by decide) (-1)

theorem calls (initial : mem) :
    ∃ ids m first second final,
      Realizes heap ids m ∧ Agrees heap data ids m ∧
      invocation xi ge .move right (ptrValue byte (ids original.id) 0) ids m first ∧
      invocation xi ge .copy copied (ptrValue byte (ids original.id) 1) ids first second ∧
      invocation xi ge .fill cleared (intValue .s32 (-1)) ids second final ∧
      Heap.Initialized ids final original (1 : Fin 3) 7 ∧
      Heap.Initialized ids final other (0 : Fin 3) 7 ∧
      Heap.Initialized ids final other (1 : Fin 3) 3 ∧
      Heap.Initialized ids final other (2 : Fin 3) 255 := by
  obtain ⟨m,live,known⟩ := (contents_iff (Genv.to_senv ge.genv_genv) initial).mp valid
  let ids := frameBlock initial.nextblock
  obtain ⟨first,a⟩ := witness xi ge (p := right)
    ((checked .move).2 (dst := original) (start := 1) (n := 2)
      (by decide) valid live known xi ge frontSlice)
  obtain ⟨_,_,_,live',known',_⟩ := a.choose_spec
  obtain ⟨second,b⟩ := witness xi ge (p := copied)
    ((checked .copy).2 (dst := other) (start := 0) (n := 2)
      (by decide) (right.final_valid valid) live' known' xi ge right.final_slice (Or.inl (by decide)))
  obtain ⟨_,_,_,live'',known'',_⟩ := b.choose_spec
  obtain ⟨final,c⟩ := witness xi ge (p := cleared)
    ((checked .fill).2 (dst := other) (start := 2) (n := 1)
      (by decide) (copied.final_valid (right.final_valid valid)) live'' known'' xi ge (-1) (by decide))
  obtain ⟨_,_,_,_,read,_⟩ := c.choose_spec
  exact ⟨ids,m,first,second,final,live,known,a,b,c,read original (1 : Fin 3) rfl,
    read other (0 : Fin 3) rfl,read other (1 : Fin 3) rfl,read other (2 : Fin 3) rfl⟩

end Tests.WriterFrame
