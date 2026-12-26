import LeanC.Contract.ProcedureArgument
import LeanC.Contract.ReaderCost
import LeanC.Contract.Observation
import LeanC.Contract.RecordClientBehavior
import LeanC.Contract.RecordClientCost

/-! A procedure consumes a live byte slice and returns the length of another
live prefix of the same allocation. The second call receives both the result
and the actual heap of the first call. Histories retain call boundaries,
including calls that wrote nothing. -/
namespace LeanC.ProcedureSequence
open LeanC.Contracts LeanC.Clight.IntegerModel LeanC.Native.Heap
open LeanC.LibcBuffer (byte)
open LeanC.LibcScan LeanC.ByteTransfer
open LeanC.LibcDifference (Slice)

abbrev History := List ConsumeRecord.History
abbrev writes := Iteration.writes ConsumeRecord.writes

variable {h : CHeap scalarTarget} {dn : Int} {n start : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {xs : Bytes n}
    {w y : Contents} {c : Int}

structure Safe (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : Bytes n)
    (r : Run Int Nat Contents History) : Prop where
  pre : ValidContents h r.initial ∧ Slice r.initial ref start xs ∧ InRange .s32 r.input
  le : r.result ≤ n
  valid : ValidContents h r.final
  «prefix» : ∃ ys : Bytes r.result, Slice r.final ref start ys
  frame : ∀ g j, g ≠ ref.id ∨ j < start ∨ start+n ≤ j → r.final g j = r.initial g j
  modifies : ∀ loc, writes r.history loc → footprint ref start n loc

/-- A provider may specify a stronger relation than the common safety
conditions. Clients keep that relation when sequencing calls. -/
structure Semantics where
  runs : ∀ {h : CHeap scalarTarget} {dn : Int} {n : Nat},
    CDynamicMemoryBlock h ⟨byte,dn⟩ → Nat → Bytes n → Behavior Int Nat Contents History
  safe : ∀ {h : CHeap scalarTarget} {dn : Int} {n start : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {xs : Bytes n} {r},
    runs ref start xs r → Safe ref start xs r
  covers : ∀ {h : CHeap scalarTarget} {dn : Int} {n start : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {xs : Bytes n} {w c},
    ValidContents h w → Slice w ref start xs → InRange .s32 c →
    ∃ len y log, runs ref start xs ⟨c,w,len,y,log⟩

namespace Semantics

variable {gs : List Type}

/-- Change the scalar of one invocation using the checked argument in the
current frame. The caller's original scalar stays in scope for subsequent
calls. Its range is an entry requirement even for a constant argument. -/
def adapt (a : Semantics) (arg : Procedure.Argument gs) : Semantics where
  runs {_ _ n} ref start xs r := InRange .s32 r.input ∧ a.runs ref start xs
    ⟨arg.value n r.input,r.initial,r.result,r.final,r.history⟩
  safe := by
    rintro h dn n start ref xs r ⟨range,run⟩
    have ok := a.safe run
    exact ⟨⟨ok.pre.1,ok.pre.2.1,range⟩,ok.le,ok.valid,ok.prefix,ok.frame,ok.modifies⟩
  covers := by
    intro h dn n start ref xs w c ok s range
    obtain ⟨m,y,log,run⟩ := a.covers ok s (arg.evaluates n c s.length range).range
    exact ⟨m,y,log,range,run⟩

@[simp] theorem adapt_forward (a : Semantics) (gs : List Type) :
    a.adapt (Procedure.Argument.forward gs) = a := by
  have same : @Semantics.runs (a.adapt (Procedure.Argument.forward gs)) = @Semantics.runs a := by
    funext h dn n ref start xs r
    exact propext ⟨fun r => r.2,fun r => ⟨(a.safe r).pre.2.2,r⟩⟩
  cases a
  simp only [adapt,Semantics.mk.injEq]
  exact same

/-- The prefix witness comes from the intermediate heap. Passing a
different allocation of the same length, or using the old contents after
a write, does not satisfy this relation. -/
def seq (a b : Semantics) : Semantics where
  runs ref start xs r := ∃ m, ∃ ys : Bytes m, ∃ y p q,
    a.runs ref start xs ⟨r.input,r.initial,m,y,p⟩ ∧ Slice y ref start ys ∧
    b.runs ref start ys ⟨r.input,y,r.result,r.final,q⟩ ∧ r.history = p ++ q
  safe := by
    rintro h dn n start ref xs r ⟨m,ys,y,p,q,first,_,second,hist⟩
    have left := a.safe first
    have right := b.safe second
    have sub : start + m ≤ start + n := Nat.add_le_add_left left.le _
    refine ⟨left.pre,Nat.le_trans right.le left.le,right.valid,right.prefix,?_,?_⟩
    · intro g j out
      exact (right.frame g j (by omega)).trans (left.frame g j out)
    · rintro loc ⟨e,member,write⟩
      rw [hist] at member
      rcases List.mem_append.mp member with before | after
      · exact left.modifies loc ⟨e,before,write⟩
      obtain ⟨same,lo,hi⟩ := right.modifies loc ⟨e,after,write⟩
      exact ⟨same,lo,Nat.lt_of_lt_of_le hi sub⟩
  covers := by
    intro h dn n start ref xs w c ok slice arg
    obtain ⟨m,y,p,first⟩ := a.covers ok slice arg
    have left := a.safe first
    obtain ⟨ys,s⟩ := left.prefix
    obtain ⟨k,z,q,second⟩ := b.covers left.valid s arg
    exact ⟨k,z,p ++ q,m,ys,y,p,q,first,s,second,rfl⟩

/-- Rebracketing preserves the complete behavior, including the order
of the calls. It need not preserve activation or scratch costs. -/
theorem seq_assoc (a b d : Semantics) (ref : CDynamicMemoryBlock h ⟨byte,dn⟩)
    (start : Nat) (xs : Bytes n) :
    ((a.seq b).seq d).runs ref start xs = (a.seq (b.seq d)).runs ref start xs := by
  funext r
  apply propext
  constructor
  · rintro ⟨k,zs,z,pq,t,⟨m,ys,y,p,q,first,s,second,hist⟩,u,third,last⟩
    refine ⟨m,ys,y,p,q ++ t,first,s,⟨k,zs,z,q,t,second,u,third,rfl⟩,?_⟩
    exact last.trans ((congrArg (· ++ t) hist).trans (List.append_assoc _ _ _))
  · rintro ⟨m,ys,y,p,qt,first,s,⟨k,zs,z,q,t,second,u,third,hist⟩,last⟩
    refine ⟨k,zs,z,p ++ q,t,⟨m,ys,y,p,q,first,s,second,rfl⟩,u,third,?_⟩
    exact last.trans ((congrArg (p ++ ·) hist).trans (List.append_assoc _ _ _).symm)

/-- The state postcondition projects out only the history. The history
clause constrains the same result and heap. The source constructor
supplies derived costs and discharges context requirements separately. -/
def spec (a : Semantics) (work : StepCost) (cells : CellCost)
    (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : Bytes n) :
    Contract Int Nat Contents (Nat × Nat) History where
  requires c w := ValidContents h w ∧ Slice w ref start xs ∧ InRange .s32 c
  ensures c w m y := ∃ log, a.runs ref start xs ⟨c,w,m,y,log⟩
  modifies _ _ := footprint ref start n
  history := a.runs ref start xs
  time := work.val
  memory := cells.val

theorem holds (a : Semantics) (work : StepCost) (cells : CellCost)
    (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : Bytes n) :
    Holds (a.spec work cells ref start xs) writes (a.runs ref start xs) work cells := by
  refine ⟨?_,fun _ run => (a.safe run).pre,fun r run => ⟨r.history,run⟩,
    fun _ run => (a.safe run).modifies,fun _ run => run,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,
    fun _ member => False.elim (List.not_mem_nil member)⟩
  rintro c w ⟨ok,s,arg⟩
  obtain ⟨m,y,log,run⟩ := a.covers ok s arg
  exact ⟨_,run,rfl,rfl⟩

/-- Interface to the run premise of `Contracts.bind_iff`. The continuation
is indexed by the length, with its contents recovered from the new heap. -/
theorem seq_runs_iff (a b : Semantics) (r : Run Int Nat Contents History) :
    (a.seq b).runs ref start xs r ↔
      ∃ u v, a.runs ref start xs u ∧
        (∃ ys : Bytes u.result, Slice v.initial ref start ys ∧ b.runs ref start ys v) ∧
        v.input = u.input ∧ v.initial = u.final ∧
        r = ⟨u.input,u.initial,v.result,v.final,u.history ++ v.history⟩ := by
  constructor
  · rintro ⟨m,ys,y,p,q,first,s,second,hist⟩
    exact ⟨_,_,first,⟨ys,s,second⟩,rfl,rfl,by rw [← hist]⟩
  · rintro ⟨u,v,first,⟨ys,s,second⟩,i,w,rfl⟩
    refine ⟨u.result,ys,u.final,u.history,v.history,first,w ▸ s,?_,rfl⟩
    rw [← i,← w]
    exact second

/-- Observable refinement. Totality on each admitted input is already
part of the implementing semantics. Resource limits are checked separately. -/
def Implements (actual required : Semantics) : Prop :=
  ∀ {h : CHeap scalarTarget} {dn : Int} {n start : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {xs : Bytes n} {r},
    actual.runs ref start xs r → required.runs ref start xs r

theorem implements_iff_holds (actual required : Semantics) (work : StepCost) (cells : CellCost) :
    actual.Implements required ↔
      ∀ {h : CHeap scalarTarget} {dn : Int} {n : Nat}
        (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : Bytes n),
        Holds (required.spec work cells ref start xs) writes
          (actual.runs ref start xs) work cells := by
  constructor
  · intro sub h dn n ref start xs
    exact {actual.holds work cells ref start xs with
      ensures := fun r run => ⟨r.history,sub run⟩
      history := fun _ run => sub run}
  · intro ok h dn n start ref xs r run
    exact (ok ref start xs).history r run

theorem Implements.adapt {a b : Semantics} (sub : a.Implements b) (arg : Procedure.Argument gs) :
    (a.adapt arg).Implements (b.adapt arg) :=
  fun run => ⟨run.1,sub run.2⟩

theorem Implements.seq {a b a' b' : Semantics}
    (first : a.Implements a') (second : b.Implements b') :
    (a.seq b).Implements (a'.seq b') := by
  intro h dn n start ref xs r run
  obtain ⟨u,v,left,⟨ys,s,right⟩,i,w,hist⟩ := (a.seq_runs_iff b r).mp run
  exact (a'.seq_runs_iff b' r).mpr ⟨u,v,first left,⟨ys,s,second right⟩,i,w,hist⟩

/-- An optional relational clause. Safety and coverage alone allow
different post-states from the same entry. -/
def Deterministic (a : Semantics) : Prop :=
  ∀ {h : CHeap scalarTarget} {dn : Int} {n : Nat}
    (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : Bytes n),
    Determines (a.runs ref start xs) id

theorem Deterministic.adapt {a : Semantics} (ha : a.Deterministic) (arg : Procedure.Argument gs) :
    (a.adapt arg).Deterministic := by
  intro h dn n ref start xs r t hr ht i w
  have eq := ha ref start xs _ _ hr.2 ht.2 (congrArg (arg.value n) i) w
  obtain ⟨_,_,out,final,history⟩ := Run.mk.inj eq
  exact Run.mk.injEq _ _ _ _ _ _ _ _ _ _ |>.mpr ⟨i,w,out,final,history⟩

theorem Deterministic.seq {a b : Semantics} (ha : a.Deterministic) (hb : b.Deterministic) :
    (a.seq b).Deterministic := by
  intro h dn n ref start xs r t hr ht i w
  obtain ⟨u,v,left,⟨ys,s,right⟩,iv,wv,rfl⟩ := (a.seq_runs_iff b r).mp hr
  obtain ⟨u',v',left',⟨ys',s',right'⟩,iv',wv',rfl⟩ := (a.seq_runs_iff b t).mp ht
  have same : u = u' := ha _ _ _ u u' left left' i w
  subst u'
  have state := wv.trans wv'.symm
  rw [← state] at s'
  have bytes : ys = ys' := by
    funext j
    exact Option.some.inj ((s.2 j).symm.trans (s'.2 j))
  subst ys'
  have last : v = v' := hb _ _ _ v v' right right' (iv.trans iv'.symm) state
  subst v'
  rfl

end Semantics

private theorem published : RecordClient.Published RecordClient.providers :=
  RecordClient.published (MemoryLibrary.readReady .search)
    (MemoryWriter.linearReady .move) (MemoryWriter.linearReady .fill)

/-- The first provider is the existing separately verified client.
Reuse its actual executions, including the search and the write log. -/
def record : Semantics where
  runs ref start xs r := ∃ log, r.history = [log] ∧
    RecordClient.runs RecordClient.providers ref start xs
      ⟨r.input,r.initial,r.result,r.final,log⟩
  safe := by
    rintro h dn n start ref xs r ⟨log,hist,run⟩
    have proof := RecordClient.holds (RecordClient.ready n) published ref start xs
    have post : ConsumeRecord.Post r.initial ref start xs r.input r.result r.final :=
      proof.ensures _ run
    have le : r.result ≤ n := by
      rw [post.count_eq]
      cases memchr xs r.input
      · exact Nat.le_refl _
      · exact Nat.sub_le _ _
    refine ⟨proof.allowed _ run,le,post.valid,?_,post.frame,?_⟩
    · exact ⟨fun j => ConsumeRecord.result xs (memchr xs r.input) (Fin.castLE le j),
        Nat.le_trans (Nat.add_le_add_left le start) post.contents.1,
        fun j => post.contents.2 (Fin.castLE le j)⟩
    · rintro loc ⟨e,member,write⟩
      rw [hist] at member
      cases List.mem_singleton.mp member
      exact proof.modifies _ run loc write
  covers := by
    intro h dn n start ref xs w c ok slice arg
    obtain ⟨r,run,rfl,rfl⟩ :=
      (RecordClient.holds (RecordClient.ready n) published ref start xs).covers c w ⟨ok,slice,arg⟩
    exact ⟨r.result,r.final,[r.history],r.history,rfl,run⟩

theorem record_runs_iff {ctx : RecordClient.Local} {P : RecordClient.Providers}
    (paid : RecordClient.Admitted ctx n) (pub : RecordClient.Published P)
    (r : Run Int Nat Contents ConsumeRecord.History) :
    record.runs ref start xs ⟨r.input,r.initial,r.result,r.final,[r.history]⟩ ↔
      RecordClient.runs P ref start xs r := by
  rw [← RecordClient.substitution paid published pub]
  refine ⟨?_,fun run => ⟨r.history,rfl,run⟩⟩
  rintro ⟨log,hist,run⟩
  have eq : r.history = log := (List.cons.inj hist).1
  subst log
  exact run

theorem record_of_post (ok : ValidContents h w) (s : Slice w ref start xs)
    (arg : InRange .s32 c) {len : Nat} (post : ConsumeRecord.Post w ref start xs c len y) :
    record.runs ref start xs ⟨c,w,len,y,[(List.range (LibcMemchr.endOfReads (memchr xs c)),
      ConsumeRecord.trace ref start xs (memchr xs c))]⟩ :=
  ⟨_,rfl,RecordClient.of_post (RecordClient.ready n) published ok s arg post⟩

theorem record_deterministic : record.Deterministic := by
  rintro h dn n ref start xs ⟨c,w,m,y,p⟩ ⟨d,v,k,z,q⟩ ⟨u,hp,first⟩ ⟨t,hq,second⟩ i j
  change c = d at i
  change w = v at j
  subst d v
  obtain ⟨_,post,log⟩ := (RecordClient.runs_iff (RecordClient.ready n) published _).mp first
  obtain ⟨_,post',log'⟩ := (RecordClient.runs_iff (RecordClient.ready n) published _).mp second
  have length : m = k := (post.unique post').1
  have state : y = z := (post.unique post').2
  have hist : u = t := Eq.trans log (Eq.symm log')
  have events : p = q := hp.trans ((congrArg (fun e => [e]) hist).trans hq.symm)
  subst k z q
  rfl

end LeanC.ProcedureSequence
