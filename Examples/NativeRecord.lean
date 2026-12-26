import Examples.SourceRecord
import LeanC.Printer.MemoryDelivery

/-! Two actual calls in the recovered image, with the first result
overwriting the count slot. The caller neither duplicates the record
algorithm nor depends on the implementations of its three imports. -/
namespace Examples.NativeRecord
open LeanC LeanC.Native LeanC.Native.Heap LeanC.Native.Resource LeanC.Native.Parameters
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.LibcScan LeanC.ConsumeRecord
open LeanC.MemoryLibrary Examples.SourceRecord
open LeanC.LibcBuffer (byte)
open LeanC.LibcDifference (Slice)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {p : program} {h : CHeap scalarTarget} {dn c d : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {w : Contents} {xs : Bytes n}
    {ids : Blocks} {m : mem} {le : temp_env} {fn : function} {k : cont}
    {xi : ExternalCalls} {R : Type} [CResourceType R] [CResource R]
    {model : SourceCharges R} {law : SourceLaw R} {limit : R}

private def invoke (needle : Nat) :=
  callCode (some (tempId 8)) (key 5) [voidPtr,intType .s32,intType .u64] (intType .u64)
    [.Etempvar (tempId 6) voidPtr,.Etempvar (tempId needle) (intType .s32),
      .Etempvar (tempId 8) (intType .u64)]

abbrev one := invocationCost standard pureCosts Native.RecordClient.bounds

private theorem use (pub : Exports p) (needle : Nat)
    (paid : Accepted model law limit ref start c n)
    (ok : ValidContents h w) (s : Slice w ref start xs)
    (live : Realizes h ids m) (known : Agrees h w ids m)
    (root : PTree.get (tempId 6) le = some (ptrValue byte (ids ref.id) start))
    (arg : PTree.get (tempId needle) le = some (intValue .s32 c))
    (count : PTree.get (tempId 8) le = some (intValue .u64 n)) :
    Executes standard one n xi (globalenv p) fn k empty_env le m (invoke needle)
      fun tr out after => tr = E0 ∧
        out = PTree.set (tempId 8) (intValue .u64 (length (memchr xs c))) le ∧
        Native.RecordClient.effect ref start xs c w ids m after := by
  have linked := checkedImport_resolves (e := empty_env) pub.unique pub.consumer (PTree.gempty ..)
  have called := pub.consumes ok s paid.2.1.choose_spec.2.2.1 live known xi
  have args : ExactArgs (globalenv p) empty_env le m
      [.Etempvar (tempId 6) voidPtr,.Etempvar (tempId needle) (intType .s32),
        .Etempvar (tempId 8) (intType .u64)] [voidPtr,intType .s32,intType .u64]
      [ptrValue byte (ids ref.id) start,intValue .s32 c,intValue .u64 n] :=
    .cons (temp_exact _ root) rfl (.cons (temp_exact _ arg) rfl (.cons (temp_exact _ count) rfl .nil))
  apply Executes.call (standard_tick _) linked args called
  rintro _ _ _ ⟨rfl,rfl,done⟩
  exact ⟨rfl,rfl,done⟩

def twice (_paid : Ready model law limit ref start xs c d) :=
  statement.Ssequence (invoke 7) (invoke 9)

def budget := sequenceCost standard pureCosts one one

theorem budget_eq (n : Nat) :
    (budget.get .head).val n = 48*n+234 ∧
    (budget.get (.tail .head)).peak.val n = 44 ∧
    (budget.get (.tail .head)).retained.val n = 0 := by
  refine ⟨?_,rfl,rfl⟩
  change 1+((1+(24*n+114+1))+(1+(1+(24*n+114+1)))) = _
  omega

theorem recoveredExports (read : Printer.Library.readC bytes = some p) : Exports p := by
  cases Option.some.inj (recovered.symm.trans read)
  exact delivery.2.2.providers

/-- Both invocations are charged at most the original input size.
The second call receives precisely the count and heap from the first.
The frame and source postcondition are retained for both calls. -/
theorem run (pub : Exports p) (paid : Ready model law limit ref start xs c d)
    (ok : ValidContents h w) (s : Slice w ref start xs)
    (live : Realizes h ids m) (known : Agrees h w ids m)
    (root : PTree.get (tempId 6) le = some (ptrValue byte (ids ref.id) start))
    (first : PTree.get (tempId 7) le = some (intValue .s32 c))
    (second : PTree.get (tempId 9) le = some (intValue .s32 d))
    (count : PTree.get (tempId 8) le = some (intValue .u64 n)) :
    Executes standard budget n xi (globalenv p) fn k empty_env le m (twice paid)
      fun tr out after => tr = E0 ∧
        PTree.get (tempId 8) out = some (intValue .u64 (length (memchr (next xs c) d))) ∧
        ∃ mid y, Native.RecordClient.effect ref start xs c w ids m mid ∧
          Agrees h y ids mid ∧ ConsumeRecord.Post w ref start xs c (length (memchr xs c)) y ∧
          Native.RecordClient.effect ref start (next xs c) d y ids mid after ∧
          ∃ z a b, Agrees h z ids after ∧
            LeanC.RecordClient.runs LeanC.RecordClient.providers ref start xs
              ⟨c,w,length (memchr xs c),y,a⟩ ∧
            LeanC.RecordClient.runs LeanC.RecordClient.providers ref start (next xs c)
              ⟨d,y,length (memchr (next xs c) d),z,b⟩ := by
  apply Executes.seq (standard_tick n) (use pub 7 paid.first ok s live known root first count)
  rintro _ _ mid ⟨rfl,rfl,effect⟩
  obtain ⟨y,agree,post⟩ := effect.2.2
  have right := use (fn := fn) (k := k) (xi := xi) pub 9 paid.second post.valid (nextSlice post)
    effect.1 agree ((PTree.gso _ _ (by decide : tempId 6 ≠ tempId 8)).trans root)
    ((PTree.gso _ _ (by decide : tempId 9 ≠ tempId 8)).trans second) (PTree.gss _ _ _)
  apply Total.weaken right
  rintro _ _ ⟨⟨out,after,rfl,silent,rfl,done⟩,cap⟩
  obtain ⟨z,final,last⟩ := done.2.2
  have leftRun := LeanC.RecordClient.of_post (admitted.ready n) publication ok s
    paid.first.2.1.choose_spec.2.2.1 post
  have rightRun := LeanC.RecordClient.of_post (admitted.ready _) publication post.valid (nextSlice post)
    paid.second.2.1.choose_spec.2.2.1 last
  refine ⟨⟨_,after,rfl,silent,PTree.gss _ _ _,mid,y,effect,agree,post,done,
    z,_,_,final,leftRun,rightRun⟩,?_⟩
  apply standard_iff.mpr
  apply (standard_iff.mp cap).relax
  · change 1+(24*length (memchr xs c)+114+1) ≤ 1+(24*n+114+1)
    have := length_le (memchr xs c)
    omega
  · exact Nat.le_refl _
  · exact Nat.le_refl _

end Examples.NativeRecord
