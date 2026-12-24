import LeanC.Native.Continuation
import Tests.TestLibcRegisterCount

/-!
Can a client keep using a saved result after another call?  The existing
`Saved.bind` rule supplies both the actual result and its post-memory.
Two separate facts are needed at the end of the suffix.  The temporary
must still hold the value, and any observations of memory must still hold.
The suffix may also update the argument registers before its call.
-/
namespace Tests

open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.LibcScan
open LeanC.Native LeanC.Native.Aggregate LeanC.Native.Heap LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (trace Eapp E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace LibcSequence
variable {h : CHeap scalarTarget} {count : Int}

/-- The caller can use each temporary as an operand in the *same*
final state. On a hit the returned pointer still supports a load there. -/
def answer (ge : genv) (e : env) (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    {k : Nat} (bytes : Bytes k) (ids : Blocks) (start : Nat) (needle : Int)
    (m : mem) (slot : Nat) : Post := fun tr out after =>
  ∃ v, ExactValue ge e out after (.Etempvar (tempId slot) voidPtr) v ∧
    LibcClient.result ref bytes ids start needle m tr v after

end LibcSequence

namespace LoweringComposition

variable {ge : genv} {fn : function} {k : cont} {e : env} {le : temp_env} {m : mem}
    {xi : ExternalCalls} {size : Nat} {left right : RStore [StepCost,Storage]}
    {p q : statement} {src dst : ident}

/-- Universal over both pieces of code. Each can be replaced using just
its execution theorem. Only reachable suffixes need to preserve the
chosen observation. The postcondition remembers the intermediate result,
memory and ordered traces as well as the final observations. -/
theorem keepAcross {P : ReturnPost} {Q : val → mem → Post}
    (first : Executes standard left size xi ge fn (.Kseq q k) e le m p
      (fun tr out after => ∃ v, out = PTree.set src v le ∧ P tr v after))
    (suffix : ∀ a v mid, P a v mid →
      Executes standard right size xi ge fn k e (PTree.set src v le) mid q (Q v mid))
    (keep : ∀ a v mid b out after, P a v mid → Q v mid b out after →
      PTree.get src out = some v ∧ P a v after) :
    Executes standard (sequenceCost standard pureCosts left right) size xi ge fn k e le m
      (.Ssequence p q) (fun tr out after =>
        ∃ a v mid b, tr = Eapp a b ∧ P a v mid ∧ Q v mid b out after ∧
          PTree.get src out = some v ∧ P a v after) := by
  apply Saved.bind src first
  intro a v mid got _
  apply Total.weaken (suffix a v mid got)
  rintro log last ⟨⟨out,after,done,h⟩,paid⟩
  exact ⟨⟨_,_,done,a,v,mid,_,rfl,got,h,keep a v mid _ out after got h⟩,paid⟩

/-- Slot freshness is sufficient. If the values differ it is also
necessary, even when the entire memory is unchanged. -/
theorem slot_iff {v w : val} (held : PTree.get src le = some v) :
    PTree.get src (PTree.set dst w le) = some v ↔ src ≠ dst ∨ w = v := by
  by_cases eq : src = dst
  · subst dst
    erw [PTree.gss]
    simp
  · erw [PTree.gso _ _ eq,held]
    exact iff_of_true rfl (.inl eq)

variable {n start : Nat} {h : CHeap scalarTarget} {count : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩} {xs : Bytes n}
    {ids : Blocks} {needle : Int} {mid after : mem} {a : trace} {v : val}

export LeanC.Native.SearchBinding.Callee (stable)

/-- Instantiate the rule on two slices of one allocation.
The needles can differ. The suffix proof must cover argument updates and
the second call from the *actual* memory. Both source array lengths are
independent of the common size at which the target bounds were quoted. -/
theorem both_answers {k' : Nat} {ys : Bytes k'} {other : Int} {i j : Nat}
    (extra : temp_env → Prop)
    (prepare : temp_env → temp_env)
    (keeps : ∀ z, PTree.get (tempId i) (prepare (PTree.set (tempId i) z le)) = some z)
    (apart : tempId i ≠ tempId j)
    (first : Executes standard left size xi ge fn (.Kseq q k) e le m p
      (fun tr out changed => ∃ z, out = PTree.set (tempId i) z le ∧
        LibcClient.result ref xs ids start needle m tr z changed))
    (suffix : ∀ tr z changed,
      LibcClient.result ref xs ids start needle m tr z changed →
      Executes standard right size xi ge fn k e (PTree.set (tempId i) z le) changed q
        (fun more out final => ∃ w, out = PTree.set (tempId j) w
          (prepare (PTree.set (tempId i) z le)) ∧
            LibcClient.result ref ys ids start other changed more w final ∧ extra out)) :
    Executes standard (sequenceCost standard pureCosts left right) size xi ge fn k e le m
      (.Ssequence p q) (fun tr out final =>
        extra out ∧
        LibcSequence.answer ge e ref xs ids start needle m i tr out final ∧
        LibcSequence.answer ge e ref ys ids start other m j tr out final) := by
  apply Total.weaken (keepAcross (Q := fun z changed more out final =>
    ∃ w, out = PTree.set (tempId j) w (prepare (PTree.set (tempId i) z le)) ∧
      LibcClient.result ref ys ids start other changed more w final ∧ extra out) first suffix ?_)
  · rintro log last ⟨⟨out,final,done,t,z,changed,u,order,_,⟨w,eq,b,ok⟩,held,a⟩,paid⟩
    refine ⟨⟨_,_,done,?_⟩,paid⟩
    rw [order,a.1,b.1]
    refine ⟨ok,⟨z,temp_exact _ held,?_⟩,⟨w,temp_exact _ ?_,rfl,b.2.1,a.2.2.1,b.2.2.2⟩⟩
    · rw [a.1] at a
      exact a
    · rw [eq]
      exact PTree.gss _ _ _
  · rintro t z changed u _ final a ⟨w,rfl,b,_⟩
    exact ⟨(slot_iff (keeps z)).mpr (.inl apart),stable a b.2.2.1⟩

/-- No final state can serve both consumers from the same register on
the empty prefix followed by a single matching byte. This obstruction
is independent of the code and both resource budgets. -/
theorem empty_hit_needs_two_slots {i : Nat} {out : temp_env} :
    ¬ (LibcSequence.answer ge e ref (k := 0) (fun _ => 7) ids start 7 m i a out after ∧
      LibcSequence.answer ge e ref (k := 1) (fun _ => 7) ids start 7 m i a out after) := by
  rintro ⟨⟨x,readX,u⟩,⟨y,readY,w⟩⟩
  have eq : y = x := (readX y).mp ((readY y).mpr rfl)
  have null := u.2.2.2.1.mpr (by simp [memchr,BoundedScan.scan])
  have miss := w.2.2.2.1.mp (eq.trans null)
  simp [memchr,BoundedScan.scan,matchByte,show convertInt .u8 7 = 7 by decide] at miss

end LoweringComposition
end Tests
