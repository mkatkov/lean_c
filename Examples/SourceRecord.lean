import LeanC.Contract.MemoryModule

/-! Reuse the published consumer. Its result supplies the next count.
The second invocation reads the live prefix of the first post-state. -/
namespace Examples.SourceRecord
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Heap
open LeanC.Contracts LeanC.Contracts.Arguments LeanC.LibcScan LeanC.ConsumeRecord
open LeanC.LibcBuffer (byte)
open LeanC.LibcDifference (Slice)
open LeanC.MemoryLibrary
open LeanC.RecordClient (procedure params)
open LeanC.SizedCall

abbrev slots := RecordClient.globals ++ [RecordClient.signature,
  Traversal.VoidPtr,CInt32Type,CUInt64Type]
abbrev Local := ScopedDraft slots

def args : (i : Fin RecordClient.formals.length) →
    @CExpr Local _ (RecordClient.formals.get i) (params.witnessAt i)
  | ⟨0,_⟩ => (show CExpr Local Traversal.VoidPtr from .var ⟨6,rfl⟩)
  | ⟨1,_⟩ => (show CExpr Local CInt32Type from .var ⟨7,rfl⟩)
  | ⟨2,_⟩ => (show CExpr Local CUInt64Type from .var ⟨8,rfl⟩)

def call : CExpr Local CUInt64Type :=
  .invoke (params := params) ⟨5,rfl⟩ args consumer.declaredTime consumer.declaredMem

theorem only : exprCalls call = [consumerSite] := rfl

def frame (id start : Nat) (c : Int) (n : Nat) : Frame where
  pointers j := if j = 6 then some (id,start) else none
  integers j := if j = 7 then some (.s32,c) else if j = 8 then some (.u64,n) else none
  separate j := by
    by_cases a : j = 6
    · subst j; exact .inr rfl
    · exact .inl (ite_eq_right a)

variable {h : CHeap scalarTarget} {dn c d : Int} {n start : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {w y : Contents} {xs : Bytes n}

theorem costs (n : Nat) : exprTimeFn call n = 64+n*52 ∧ exprMemFn call n = 13 := by
  change 3+RecordClient.work.val n+1 = _ ∧
    max 0 (max 0 (max 0 (RecordClient.cells.val n+0))) = _
  have := RecordClient.cost n
  omega

def charge (n : Nat) : SourceCosts := useCost call consumerSite only procedure.price n

variable {R : Type} [CResourceType R] [CResource R] (model : SourceCharges R)
    (law : SourceLaw R) (limit : R)

def Accepted (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (c : Int) (n : Nat) :=
  let f := frame ref.id start c n
  PointerAt f call 0 ref start true ∧ IntegerAt f call 1 .s32 c ∧
    ∃ term, Checked (ScopedDraft.empty slots) call consumerSite procedure.price 2 term
      f.integers n (64+n*52) 13 model law limit

theorem accepted (s : Slice w ref start xs) (arg : InRange .s32 c) :
    Accepted model law limit ref start c n ↔ law.covers (charge n model) limit := by
  let f := frame ref.id start c n
  have count : IntegerAt f call 2 .u64 n := ⟨8,rfl,rfl,s.length,HEq.rfl⟩
  obtain ⟨term,actual⟩ := count.count
  constructor
  · rintro ⟨_,_,t,checked⟩
    exact checked.paid.additional.2
  · intro fits
    refine ⟨⟨6,rfl,rfl,Nat.le_trans (Nat.le_add_right _ _) s.1⟩,
      ⟨7,rfl,rfl,arg,HEq.rfl⟩,term,?_⟩
    apply (prepared.checked_iff model only).mpr
    exact ⟨actual,.derive trivial trivial,trivial,Nat.le_of_eq (costs n).1,Nat.le_of_eq (costs n).2,fits⟩

theorem length_le (hit : Option (Fin n)) : length hit ≤ n := by
  cases hit with
  | none => exact Nat.le_refl _
  | some _ => exact Nat.sub_le _ _

def next (xs : Bytes n) (c : Int) : Bytes (length (memchr xs c)) :=
  fun j => result xs (memchr xs c) (Fin.castLE (length_le _) j)

theorem nextSlice (post : Post w ref start xs c (length (memchr xs c)) y) :
    Slice y ref start (next xs c) :=
  ⟨Nat.le_trans (Nat.add_le_add_left (length_le _) start) post.contents.1,
    fun j => post.contents.2 (Fin.castLE (length_le _) j)⟩

/-- Each call has its own actual size. The additional joint requirement
is essential even when both calls would be admitted separately. -/
structure Ready (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : Bytes n)
    (c d : Int) : Prop where
  first : Accepted model law limit ref start c n
  second : Accepted model law limit ref start d (length (memchr xs c))
  joint : law.covers (SourceCosts.seq (charge n) (charge (length (memchr xs c))) model) limit

variable {model law limit}

theorem Ready.bounds (paid : Ready model law limit ref start xs c d) :
    let m := length (memchr xs c)
    ((call.usage n).seq (call.usage m)).Fits (128+n*104) 13 ∧
    (CResource.seqCombine
      (CExpr.operationPaths law (quote 5 procedure.price id n model) call none)
      (CExpr.operationPaths law (quote 5 procedure.price id m model) call none)).Fits limit := by
  obtain ⟨_,a⟩ := paid.first.2.2
  obtain ⟨_,b⟩ := paid.second.2.2
  have combined := seq_fits a b limit ⟨trivial,paid.joint⟩
  have := length_le (memchr xs c)
  exact ⟨combined.1.relax (by omega) (Nat.le_refl _),combined.2⟩

/-- Use the consumer contract twice without inspecting search or either
writer. No hypothesis about the second heap is supplied by the caller. -/
theorem run (paid : Ready model law limit ref start xs c d)
    (ok : ValidContents h w) (s : Slice w ref start xs) :
    ∃ mid final a b,
      RecordClient.runs RecordClient.providers ref start xs
        ⟨c,w,length (memchr xs c),mid,a⟩ ∧
      RecordClient.runs RecordClient.providers ref start (next xs c)
        ⟨d,mid,length (memchr (next xs c) d),final,b⟩ := by
  have a := consumerContract ref start xs
  have b := consumerContract ref start (next xs c)
  obtain ⟨⟨input,init,l,mid,log⟩,r,hc,hw⟩ := a.covers c w ⟨ok,s,paid.first.2.1.choose_spec.2.2.1⟩
  change input = c at hc
  change init = w at hw
  subst input init
  have post : Post w ref start xs c l mid := a.ensures _ r
  have eq := post.count_eq
  subst l
  obtain ⟨⟨input,init,k,final,log'⟩,r',hd,hm⟩ :=
    b.covers d mid ⟨post.valid,nextSlice post,paid.second.2.1.choose_spec.2.2.1⟩
  change input = d at hd
  change init = mid at hm
  subst input init
  have done : Post mid ref start (next xs c) d k final := b.ensures _ r'
  have eq := done.count_eq
  subst k
  exact ⟨mid,final,log,log',r,r'⟩

end Examples.SourceRecord
