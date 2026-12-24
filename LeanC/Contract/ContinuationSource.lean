import LeanC.Contract.Continuation

/-! A saved address belongs to the original live allocation throughout
the sequence. Each use has its own argument evaluation and
ordered list of probes. The final consumer can load the first address. -/
namespace LeanC.LocalBinding.Pointer
open Clight Clight.IntegerModel LibcScan Native.Heap Contracts BoundedScan

variable {b : Pointer} {s t : List Type} {a z : Ref s} {p : Locals s t}
    {e : CExpr (ScopedDraft t) CInt32Type}
    {h : CHeap scalarTarget} {w : Contents} {count : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
    {n start : Nat} {xs : Nat → Int} {x : Int}

/-- Only the prefix justified by the live slice can be used. -/
theorem restrict {k m : Nat}
    (full : LibcDifference.Slice w ref start (take xs m)) (le : k ≤ m) :
    LibcDifference.Slice w ref start (take xs k) :=
  ⟨Nat.le_trans (Nat.add_le_add_left le _) full.1,fun i => full.2 ⟨i.val,Nat.lt_of_lt_of_le i.isLt le⟩⟩

namespace Continues

theorem initial_le (q : Continues b a z p e) (n : Nat) : n ≤ q.extent n := by
  induction q with
  | observe => exact Nat.le_refl _
  | save r next ih => exact Nat.le_trans ih (Nat.le_max_right _ _)
  | store _ _ ih => exact ih

theorem updated {k : Nat} (a : LibcDifference.Slice w ref start (take xs k))
    (i : Fin count.toNat) {j : Nat} (pos : i.val = start+j) (v : Int) :
    LibcDifference.Slice (write w ref i v) ref start (take (replace xs j v) k) := by
  refine ⟨a.1,fun r => ?_⟩
  simp only [write,pos,true_and,Nat.add_left_cancel_iff,take,replace]
  split
  · rfl
  · exact a.2 r

theorem index_bound (a : LibcDifference.Slice w ref start (take xs n)) (x : Int)
    (i : Nat) (hit : index xs n x = some i) : start+i < count.toNat := by
  obtain ⟨j,_,rfl⟩ := Option.map_eq_some_iff.mp hit
  exact Nat.lt_of_lt_of_le (Nat.add_lt_add_left j.isLt start) a.1

def limits (n : Nat) :
    {s t : List Type} → {a z : Ref s} → {p : Locals s t} →
    {e : CExpr (ScopedDraft t) CInt32Type} → Continues b a z p e → List Nat
  | _,_,_,_,_,_, .observe .. => []
  | _,_,_,_,_,_, .save r next => r.size n :: next.limits n
  | _,_,_,_,_,_, .store _ next => next.limits n

/-- Operationally the branch uses the last actual result. Calls take
the argument values obtained from the original, unchanged formals. -/
def Runs (w : Contents) (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    (start : Nat) (xs : Nat → Int) (n : Nat) (x : Int) (held : Option Nat)
    (answer : Int) (reads : List Nat) :
    {s t : List Type} → {a z : Ref s} → {p : Locals s t} →
    {e : CExpr (ScopedDraft t) CInt32Type} → Continues b a z p e →
      Option Nat → List (List Nat) → List (Nat × Int) → Prop
  | _,_,_,_,_,_, .observe first _ hit, latest, logs, changes =>
    logs = [] ∧ changes = [] ∧
      (if latest.isNone then b.use else hit).Eval first w ref held answer reads
  | _,_,_,_,_,_, .save r next, _, logs, changes =>
    ∃ key visits tail result final,
      r.key.Evaluates (b.inputs n x) key ∧ r.count.Evaluates (b.inputs n x) (r.size n) ∧
      traversals (LibcLoop.inv (take xs (r.size n))) (LibcLoop.body ref (take xs (r.size n)) start)
        ⟨(),key,result,final,visits⟩ ∧ logs = visits :: tail ∧
      next.Runs w ref start xs n x held answer reads (result.map (fun p => p.1.val)) tail changes
  | _,_,_,_,_,_, .store u next, latest, logs, changes =>
    let selected := b.writers u.provider.toNat
    ∃ j, ∃ cell : Fin count.toNat, ∃ v result after tail, latest = some j ∧ cell.val = start+j ∧
      u.term.Evaluates (b.inputs n x) v ∧
      selected.body.runs ref cell selected.domain ⟨v,w,result,after,((ref.id,cell.val),result)⟩ ∧
      changes = (j,result) :: tail ∧
      next.Runs after ref start (replace xs j result) n x held answer reads latest logs tail

inductive History : List Nat → List (List Nat) → Prop where
  | nil : History [] []
  | cons {k ks visits logs} : List.length visits ≤ k → History ks logs → History (k :: ks) (visits :: logs)

theorem correct (q : Continues b a z p e) {original : Contents} {initial : Nat → Int}
    (valid : ValidContents h original) (before : LibcDifference.Slice original ref start (take initial n))
    (ok : ValidContents h w) (full : LibcDifference.Slice w ref start (take xs (q.extent n)))
    (arg : InRange .s32 x) (latest : Option Nat)
    (live : ∀ i, latest = some i → start+i < count.toNat)
    (enabled : (q.outcome n x xs latest).enabled)
    (keep : (q.outcome n x xs latest).use = .readByte →
      LiveBinding.SameByte original (applyWrites w ref.id start (q.outcome n x xs latest).changes)
        ref ref (GuardedRead.address start (memchr (take initial n) x))) :
    let held := GuardedRead.address start (memchr (take initial n) x)
    let out := q.outcome n x xs latest
    let run := q.Runs w ref start xs n x held
    (∃ logs, run (out.use.value (take initial n) x) (out.use.reads held) latest logs out.changes) ∧
    ∀ answer reads logs changes, run answer reads latest logs changes →
      answer = out.use.value (take initial n) x ∧ reads = out.use.reads held ∧
        History (q.limits n) logs ∧ changes = out.changes := by
  induction q generalizing latest xs w with
  | observe first last hit =>
    intro held out run
    have transfer {v reads} : out.use.Eval first w ref held v reads ↔
        out.use.Eval first original ref held v reads := by
      cases mode : out.use with
      | isNull => exact Iff.rfl
      | readByte => exact (LiveBinding.guarded valid ok (keep mode)).symm
    have eq {v reads} := (transfer (v := v) (reads := reads)).trans
      (out.use.eval_iff first valid before (needle := x) (complete (matchByte (take initial n) x)).spec.2.1)
    constructor
    · exact ⟨[],rfl,rfl,eq.mpr ⟨rfl,rfl⟩⟩
    · rintro answer reads logs changes ⟨rfl,rfl,ev⟩
      exact ⟨(eq.mp ev).1,(eq.mp ev).2,.nil,rfl⟩
  | store u next ih =>
    cases latest with
    | none => exact False.elim enabled
    | some j =>
      let cell : Fin count.toNat := ⟨start+j,live _ rfl⟩
      have value := u.arguments n x before.length arg
      let selected := b.writers u.provider.toNat
      have pre := u.admitted n x before.length arg
      have validCall := (selected.body.realizes ref cell selected.domain).refine
        (selected.verified ref cell)
      have step := ih (ValidContents.write ok ref cell value.range)
        (updated full cell (j := j) rfl (u.value n x)) _ live enabled keep
      constructor
      · obtain ⟨logs,rest⟩ := step.1
        refine ⟨logs,j,cell,_,u.value n x,_,_,rfl,rfl,value,?_,rfl,rest⟩
        exact ⟨ok,value.range,pre,(WriteThrough.Rhs.Meets.result ref cell selected.verified
          value.range pre).symm,rfl,rfl⟩
      · rintro v reads logs changes ⟨_,i,k,result,after,tail,eq,pos,ev,call,rfl,rest⟩
        cases eq
        have same : i = cell := Fin.ext pos
        have actual := Option.some.inj (ev.correct.symm.trans value.correct)
        subst i k
        have post : result = u.value n x ∧ after = write w ref cell result :=
          validCall.ensures _ call
        obtain ⟨rfl,rfl⟩ := post
        obtain ⟨val,rd,hist,rfl⟩ := step.2 _ _ _ _ rest
        exact ⟨val,rd,hist,rfl⟩
  | save r next ih =>
    intro held out run
    have slice := restrict full (show r.size n ≤ max (r.size n) (next.extent n) from Nat.le_max_left _ _)
    have rest := restrict full (show next.extent n ≤ max (r.size n) (next.extent n) from Nat.le_max_right _ _)
    obtain ⟨key,len⟩ := r.arguments n x before.length arg slice.length
    have checked := LibcLoop.checked ref (take xs (r.size n)) slice.1 (b.ready (r.size n))
    have step := ih ok rest _ (index_bound slice (r.needle n x)) enabled keep
    constructor
    · obtain ⟨⟨_,i,result,final,visits⟩,tr,_,hi⟩ :=
        checked.covers () (r.needle n x) ⟨key.range,slice.length,slice.range ok⟩
      change i = r.needle n x at hi
      subst i
      obtain ⟨tail,after⟩ := step.1
      have eq : result = scan (matchByte (take xs (r.size n)) (r.needle n x)) 0 :=
        ((checked.ensures _ tr).1.eq_scan)
      subst result
      refine ⟨visits :: tail,_,visits,tail,_,final,key,len,tr,rfl,?_⟩
      simpa only [out,held,outcome,index,memchr,Option.map_map,Function.comp_def] using after
    · rintro answer reads logs changes ⟨k,visits,tail,result,final,actual,_,tr,rfl,after⟩
      have same := Option.some.inj (actual.correct.symm.trans key.correct)
      subst k
      have eq : result = scan (matchByte (take xs (r.size n)) (r.needle n x)) 0 :=
        (checked.ensures _ tr).1.eq_scan
      subst result
      obtain ⟨v,d,history,written⟩ := step.2 answer reads tail changes (by
        simpa only [held,index,memchr,Option.map_map,Function.comp_def] using after)
      exact ⟨v,d,.cons (checked.history _ tr).2 history,written⟩

end Continues

namespace Block
variable (c : Block b)

def selected (xs : Nat → Int) (n : Nat) (x : Int) := (c.outcome xs n x).use
def answer (xs : Nat → Int) (n : Nat) (x : Int) := (c.selected xs n x).value (take xs n) x

structure Log where
  visits : List (List Nat)
  reads : List Nat
  changes : List (Nat × Int)

/-- Writes designate the same allocation and absolute offset as the caller. -/
def writes (id start : Nat) (log : Log) (loc : Nat × Nat) :=
  ∃ entry ∈ log.changes, loc = (id,start+entry.1)

def runs (w : Contents) (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    (start : Nat) (xs : Nat → Int) (n : Nat) (x : Int) : Behavior Unit Int Contents Log := fun r =>
  r.initial = w ∧ r.final = applyWrites w ref.id start r.history.changes ∧
  ∃ result visits rest final,
    traversals (LibcLoop.inv (take xs n)) (LibcLoop.body ref (take xs n) start)
      ⟨(),x,result,final,visits⟩ ∧ r.history.visits = visits :: rest ∧
    c.checked.Runs w ref start xs n x (GuardedRead.address start (result.map Prod.fst))
      r.result r.history.reads (result.map fun p => p.1.val) rest r.history.changes

/-- The writer updates exactly the recorded cells. This frame theorem
also covers locations whose old contents were unknown. -/
theorem outside {id g i : Nat} {changes : List (Nat × Int)}
    (apart : ∀ entry ∈ changes, (g,i) ≠ (id,start+entry.1)) :
    applyWrites w id start changes g i = w g i := by
  induction changes generalizing w with
  | nil => rfl
  | cons entry rest ih =>
    have ne : ¬ (g = id ∧ i = start+entry.1) := fun eq =>
      apart entry (.head _) (Prod.ext eq.1 eq.2)
    exact (ih (w := fun k j => if k = id ∧ j = start+entry.1 then some entry.2 else w k j)
      (fun e h => apart e (.tail _ h))).trans (ite_eq_right ne)

/-- Disjointness suffices. The full rule also accepts an overwrite
followed by restoration before the observation. -/
theorem safeOfFrame (enabled : (c.outcome xs n x).enabled)
    (apart : ∀ i, GuardedRead.address start (memchr (take xs n) x) = some i →
      ∀ entry ∈ (c.outcome xs n x).changes, i ≠ start + entry.1) :
    c.Safe w ref start xs n x := by
  refine ⟨enabled,?_⟩
  intro _ i hit
  have same : c.final w ref.id start xs n x ref.id i = w ref.id i :=
    outside (fun entry member eq => apart i hit entry member (congrArg Prod.snd eq))
  unfold read? CDynamicMemoryBlock.atIndex?
  simp only [boundedIndex?,Int.toNat_natCast]
  split <;> first | exact same | rfl

def spec (w : Contents) (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (start : Nat) (xs : Nat → Int) (n : Nat) (x : Int) :
    Contract Unit Int Contents (Nat × Nat) Log where
  requires _ y := y = w ∧ ValidContents h y ∧ InRange .s32 x ∧
    LibcDifference.Slice y ref start (take xs (c.checked.extent n)) ∧ c.Safe y ref start xs n x
  ensures _ y v final := v = c.answer xs n x ∧ final = c.final y ref.id start xs n x
  modifies _ _ loc := ∃ entry ∈ (c.outcome xs n x).changes, loc = (ref.id,start+entry.1)
  history r := Continues.History (n :: c.checked.limits n) r.history.visits ∧
    r.history.reads = (c.selected xs n x).reads (GuardedRead.address start (memchr (take xs n) x)) ∧
    r.history.changes = (c.outcome xs n x).changes
  time := c.body.work.val
  memory := c.body.cells.val

theorem source {ctx : Nat → ScopedDraft b.scope} (ready : c.Prepared ctx)
    (ok : ValidContents h w)
    (full : LibcDifference.Slice w ref start (take xs (c.checked.extent n)))
    (arg : InRange .s32 x) (safe : c.Safe w ref start xs n x) :
    CContext.Satisfies (ctx n) (c.spec w ref start xs n x) (writes ref.id start)
      (c.runs w ref start xs n x) c.body.work c.body.cells
      (c.body.usingProviders b.price n) := by
  have slice := restrict full (c.checked.initial_le n)
  have checked := LibcLoop.checked ref (take xs n) slice.1 (b.ready n)
  have rest := c.checked.correct ok slice ok full arg _ (Continues.index_bound slice x) safe.1 safe.2
  have post : ∀ r, c.runs w ref start xs n x r →
      (c.spec w ref start xs n x).ensures r.input r.initial r.result r.final ∧
      (c.spec w ref start xs n x).history r := by
    rintro ⟨_,y,v,after,logs,reads,changes⟩ ⟨startEq,finish,result,visits,tail,fin,tr,eq,run⟩
    change y = w at startEq
    change logs = visits :: tail at eq
    change after = applyWrites w ref.id start changes at finish
    subst y logs after
    have same : result = scan (matchByte (take xs n) x) 0 := (checked.ensures _ tr).1.eq_scan
    subst result
    obtain ⟨val,rd,history,rfl⟩ := rest.2 v reads tail changes (by
      simpa only [Continues.index,memchr,Option.map_map,Function.comp_def] using run)
    exact ⟨⟨val,rfl⟩,.cons (checked.history _ tr).2 history,rd,rfl⟩
  refine ⟨⟨?_,fun r run => by rw [run.1]; exact ⟨rfl,ok,arg,full,safe⟩,fun r run => (post r run).1,?_,
    fun r run => (post r run).2,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,by simp [spec]⟩,
    (c.body.accepted (ready.paid n)).1,ready.priced n⟩
  · rintro ⟨⟩ y pre
    have eq : y = w := pre.1
    subst y
    obtain ⟨⟨_,i,result,fin,visits⟩,tr,_,hi⟩ := checked.covers () x ⟨arg,slice.length,slice.range ok⟩
    change i = x at hi
    subst i
    have same : result = scan (matchByte (take xs n) x) 0 := (checked.ensures _ tr).1.eq_scan
    subst result
    obtain ⟨tail,after⟩ := rest.1
    refine ⟨⟨(),w,c.answer xs n x,c.final w ref.id start xs n x,visits :: tail,
        (c.selected xs n x).reads (GuardedRead.address start (memchr (take xs n) x)),
        (c.outcome xs n x).changes⟩,⟨rfl,rfl,_,_,tail,fin,tr,rfl,?_⟩,rfl,rfl⟩
    simpa only [answer,selected,outcome,Continues.index,memchr,Option.map_map,Function.comp_def] using after
  · rintro r run loc ⟨entry,member,eq⟩
    exact ⟨entry,((post r run).2.2.2 ▸ member),eq⟩

end Block
end LeanC.LocalBinding.Pointer
