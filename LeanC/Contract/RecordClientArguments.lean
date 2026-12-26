import LeanC.Contract.Arguments
import LeanC.Contract.RecordClientBehavior
import LeanC.Contract.RecordClientUsage

/-! Recover each argument from the actual typed invocation. The search
result is a position in the original live slice. Argument slots reused by
the writers are read after staging their new values. -/
namespace LeanC.RecordClient
open LeanC.Contracts LeanC.Contracts.Arguments LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.Native.Heap LeanC.LibcScan
open LeanC.LibcBuffer (byte)
open LeanC.LibcDifference (Slice)
open LeanC.ConsumeRecord (remaining partition)

variable {h : CHeap scalarTarget} {dn c : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {w : Contents} {xs : Bytes n}
    {ctx : Local} {P : Providers}

def frame (id root base : Nat) (suffix saved : Option Nat) (c : Int) (n : Nat) :
    Arguments.Frame where
  pointers j :=
    if j = 5 then some (id,root)
    else if j = 6 then some (id,base)
    else if j = 9 then suffix.map (id,·)
    else if j = 10 then saved.map (id,·) else none
  integers j := if j = 7 then some (.s32,c) else if j = 8 then some (.u64,n) else none
  separate j := by
    by_cases a : j = 7
    · subst j; exact .inl rfl
    by_cases b : j = 8
    · subst j; exact .inl rfl
    exact .inr (by simp [a,b])

def searchFrame (id start : Nat) (c : Int) (n : Nat) := frame id start start none none c n
def moveFrame (id start : Nat) (c : Int) (i : Fin n) :=
  frame id start start (some (start+(i.val+1))) (some (start+i.val)) c (remaining i)
def fillFrame (id start : Nat) (i : Fin n) :=
  frame id (start+remaining i) start (some (start+(i.val+1))) (some (start+i.val)) 0 (i.val+1)

/-- The position, value and actual argument expression agree. The
context covers the provider's published charge at precisely this size. -/
abbrev Counted (ctx : Local) (f : Arguments.Frame) (call : CExpr Local Traversal.VoidPtr) :=
  Arguments.CountedAt ctx f call 2

def Bound (ctx : Local) (ref : CDynamicMemoryBlock h ⟨byte,dn⟩)
    (start : Nat) (xs : Bytes n) (c : Int) : Prop :=
  let f := searchFrame ref.id start c n
  Search f searchCall ref start c n ∧
  Counted ctx f searchCall searchSite Traversal.search.price n ∧
  ∀ i : Fin n, memchr xs c = some i →
    let m := moveFrame ref.id start c i
    let z := fillFrame ref.id start i
    m.pointers 10 = some (ref.id,start+i.val) ∧
    start+i.val < dn.toNat ∧ prepared ref start i ∧
    PointerAt m moveCall 0 ref start true ∧
    PointerAt m moveCall 1 ref (start+(i.val+1)) ∧
    Counted ctx m moveCall moveSite MemoryWriter.move.price (remaining i) ∧
    PointerAt z fillCall 0 ref (start+remaining i) true ∧
    IntegerAt z fillCall 1 .s32 0 ∧
    Counted ctx z fillCall fillSite MemoryWriter.fill.price (i.val+1)

theorem bound (paid : Admitted ctx n) (s : Slice w ref start xs) (arg : InRange .s32 c) :
    Bound ctx ref start xs c := by
  have fits := s.1
  have search : Search (searchFrame ref.id start c n) searchCall ref start c n :=
    ⟨⟨6,rfl,rfl,by omega⟩,⟨7,rfl,rfl,arg,HEq.rfl⟩,⟨8,rfl,rfl,s.length,HEq.rfl⟩,rfl⟩
  refine ⟨search,⟨rfl,search.count,paid.search,paid.searchPrice⟩,?_⟩
  intro i hit
  have args := prepare s i
  have pos := Nat.zero_lt_of_lt i.isLt
  have split := partition i
  have held : IntegerAt (moveFrame ref.id start c i) moveCall 2 .u64 (remaining i) :=
    ⟨8,rfl,rfl,args.2.2.1.range,HEq.rfl⟩
  have cut : IntegerAt (fillFrame ref.id start i) fillCall 2 .u64 (i.val+1 : Nat) :=
    ⟨8,rfl,rfl,args.1.range,HEq.rfl⟩
  exact ⟨rfl,(s.read_hit hit).1,args,⟨5,rfl,rfl,by omega⟩,⟨9,rfl,rfl,by omega⟩,
    ⟨rfl,held.count,paid.move pos,paid.movePrice i⟩,⟨5,rfl,rfl,by omega⟩,
    ⟨7,rfl,rfl,by decide,HEq.rfl⟩,⟨rfl,cut.count,paid.fill pos,paid.fillPrice i⟩⟩

/-- A single certificate for every admitted source execution and any
choice of providers satisfying the published behavior. -/
theorem checked (paid : Admitted ctx n) (pub : Published P)
    {r : Run Int Nat Contents ConsumeRecord.History} (run : runs P ref start xs r) :
    Bound ctx ref start xs r.input ∧
    ConsumeRecord.Post r.initial ref start xs r.input r.result r.final ∧
    (spec ref start xs).history r ∧
    (usage (memchr xs r.input)).Fits (work.val n) (cells.val n) ∧
    ctx.requiresCost work cells ∧ ctx.requiresResources (activation (memchr xs r.input)) := by
  obtain ⟨pre,post,hist⟩ := (runs_iff paid pub r).mp run
  exact ⟨bound paid pre.2.1 pre.2.2,post,hist,usage_fits _,paid.accepted.2,
    (paid.additional _).2⟩

end LeanC.RecordClient
