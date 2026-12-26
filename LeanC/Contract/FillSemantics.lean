import LeanC.Contract.ProcedureSequence
import LeanC.Contract.WriterCost

/-! A pointer-returning fill can feed a procedure on the same live slice.
The writer returns the destination. The count carried by the caller
remains unchanged, including at a one-past empty slice. -/
namespace LeanC.ProcedureSequence
open Contracts Clight.IntegerModel Native.Heap LibcScan
open LibcBuffer (byte)
open LibcDifference (Slice)

variable {h : CHeap scalarTarget} {dn : Int} {n start : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {xs : Bytes n}
    {w y : Contents} {c : Int} {r : Run Int Nat Contents History}

/-- Keep the original writer execution and store history. The extra
slice premise supplies the caller's input convention for a live prefix. -/
def fill : Semantics where
  runs {_ _ n} ref start xs r :=
    Slice r.initial ref start xs ∧ InRange .s32 r.input ∧ r.result = n ∧
    ∃ v log, MemoryWriter.fillRuns r.initial ref start n r.input
      ⟨(),r.initial,v,r.final,log⟩ ∧ r.history = [([],log)]
  safe := by
    rintro h dn n start ref xs r ⟨s,arg,len,v,log,run,hist⟩
    have paid := MemoryWriter.fill_correct (dst := ref) (w := r.initial)
      (MemoryWriter.linearReady .fill) s.1 arg
    obtain ⟨_,same,valid,slice⟩ := paid.ensures _ run
    refine ⟨⟨(paid.allowed _ run).2,s,arg⟩,Nat.le_of_eq len,valid,?_,?_,?_⟩
    · rw [len]
      exact ⟨_,slice⟩
    · intro g j out
      change r.final = (ByteTransfer.fill r.initial ref start n s.1 r.input).final at same
      rw [same]
      exact ByteTransfer.Plan.final_frame _ out
    · rintro loc ⟨e,member,write⟩
      rw [hist] at member
      cases List.mem_singleton.mp member
      exact paid.modifies _ run loc write
  covers := by
    intro h dn n start ref xs w c ok s arg
    have paid := MemoryWriter.fill_correct (dst := ref) (w := w)
      (MemoryWriter.linearReady .fill) s.1 arg
    obtain ⟨⟨⟨⟩,_,v,y,log⟩,run,_,rfl⟩ := paid.covers () w ⟨rfl,ok⟩
    exact ⟨n,y,[([],log)],s,arg,rfl,v,log,run,rfl⟩

theorem fill_length (run : fill.runs ref start xs r) : r.result = n :=
  run.2.2.1

/-- The actual returned pointer fixes both the generation and offset.
An equally long live allocation cannot replace it. -/
theorem fill_result (run : fill.runs ref start xs r) :
    ∃ v : Nat × Nat, ∃ log, MemoryWriter.fillRuns r.initial ref start n r.input
      ⟨(),r.initial,v,r.final,log⟩ ∧ v = (ref.id,start) ∧ r.history = [([],log)] := by
  obtain ⟨s,arg,_,v,log,actual,hist⟩ := run
  have paid := MemoryWriter.fill_correct (dst := ref) (w := r.initial)
    (MemoryWriter.linearReady .fill) s.1 arg
  exact ⟨v,log,actual,(paid.ensures _ actual).1,hist⟩

theorem fill_post (s : Slice w ref start xs) (arg : InRange .s32 c)
    {m : Nat} {log : History} (run : fill.runs ref start xs ⟨c,w,m,y,log⟩) :
    let p := ByteTransfer.fill w ref start n s.1 c
    m = n ∧ p.post y ∧ log = [([],List.ofFn p.event)] := by
  obtain ⟨v,stores,actual,_,hist⟩ := fill_result run
  have paid := MemoryWriter.fill_correct (dst := ref) (w := w)
    (MemoryWriter.linearReady .fill) s.1 arg
  exact ⟨fill_length run,(paid.ensures _ actual).2,hist.trans
    (congrArg (fun events => [([],events)]) (paid.history _ actual))⟩

theorem fill_of_post (ok : ValidContents h w) (s : Slice w ref start xs)
    (arg : InRange .s32 c) (post : (ByteTransfer.fill w ref start n s.1 c).post y) :
    fill.runs ref start xs ⟨c,w,n,y,[([],List.ofFn (ByteTransfer.fill w ref start n s.1 c).event)]⟩ := by
  obtain ⟨m,z,log,run⟩ := fill.covers ok s arg
  obtain ⟨rfl,done,rfl⟩ := fill_post s arg run
  rw [show y = z from post.1.trans done.1.symm]
  exact run

theorem fill_final (ok : ValidContents h w) (s : Slice w ref start xs)
    (arg : InRange .s32 c) :
    let p := ByteTransfer.fill w ref start n s.1 c
    fill.runs ref start xs ⟨c,w,n,p.final,[([],List.ofFn p.event)]⟩ :=
  fill_of_post ok s arg ⟨rfl,ByteTransfer.Plan.final_valid _ ok,ByteTransfer.Plan.final_slice _⟩

theorem fill_deterministic : fill.Deterministic := by
  rintro h dn n ref start xs ⟨c,w,m,y,log⟩ ⟨d,z,k,t,events⟩ u v i initial
  change c = d at i
  change w = z at initial
  subst d z
  obtain ⟨_,s,arg⟩ := (fill.safe u).pre
  change Slice w ref start xs at s
  change InRange .s32 c at arg
  obtain ⟨rfl,p,rfl⟩ := fill_post s arg u
  obtain ⟨rfl,q,rfl⟩ := fill_post s arg v
  rw [show y = t from p.1.trans q.1.symm]

end LeanC.ProcedureSequence
