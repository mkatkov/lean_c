import LeanC.Native.RecordClient
import LeanC.Native.Writer
import LeanC.Native.SearchBinding
import LeanC.Contract.RecordClientLocate

/-! The client is parametric over three published implementations.
The search and both writes use the caller's actual pointer, count and
post-call memory. The two write extents partition the input slice. -/
namespace LeanC.Native.RecordClient
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Heap
open LeanC.Native.Resource LeanC.Native.Parameters LeanC.Native.Aggregate
open LeanC.LibcBuffer (byte)
open LeanC.LibcDifference (Slice)
open LeanC.LibcScan LeanC.ConsumeRecord
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

structure Links (ge : genv) (e : env) (searchFn moveFn fillFn : function) : Prop where
  search : Traversal.search.Implements searchFn
  move : Writer.Implements .move moveFn
  fill : Writer.Implements .fill fillFn
  searchAt : Resolves ge e (Static.poolId 0 1) (.Internal searchFn)
    [voidPtr,intType .s32,intType .u64] voidPtr
  moveAt : Resolves ge e (Static.poolId 0 4) (.Internal moveFn)
    [voidPtr,voidPtr,intType .u64] voidPtr
  fillAt : Resolves ge e (Static.poolId 0 2) (.Internal fillFn)
    [voidPtr,intType .s32,intType .u64] voidPtr

variable {h : CHeap scalarTarget} {dn c : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {w : Contents} {xs : Bytes n}
    {ids : Blocks} {ge : genv} {xi : ExternalCalls} {fn : function} {k : cont}
    {e : env} {le : temp_env} {m : mem} {i : Fin n}
    {searchFn moveFn fillFn : function}

def effect (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : Bytes n) (c : Int)
    (w : Contents) (ids : Blocks) (m after : mem) : Prop :=
  Realizes h ids after ∧
  Mem.unchanged_on (Transfer.outside m (ids ref.id) start n) m after ∧
  ∃ y, Agrees h y ids after ∧ ConsumeRecord.Post w ref start xs c (length (memchr xs c)) y

def post (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : Bytes n) (c : Int)
    (w : Contents) (ids : Blocks) (m : mem) : Resource.Post := fun tr out after =>
  tr = E0 ∧ effect ref start xs c w ids m after ∧
  PTree.get (tempId 5) out = some (intValue .u64 (length (memchr xs c)))

private abbrev cost (steps peak : Nat) :=
  costs ⟨fun _ => steps⟩ ⟨fun _ => peak⟩ CResource.zero

private theorem reprice {t u : StepCost} {a b : CellCost} {r : Nat}
    {body : statement} {P : Resource.Post}
    (run : Executes standard (costs t a CResource.zero) r xi ge fn k e le m body P)
    (time : t.val r ≤ u.val n) (peak : a.val r ≤ b.val n) :
    Executes standard (costs u b CResource.zero) n xi ge fn k e le m body P :=
  StatementCost.repriceRecorded (finish := fun xs => P (events xs)) run time peak (Nat.le_refl _)

private theorem clearCall {mid : mem} (links : Links ge e searchFn moveFn fillFn)
    (ok : ValidContents h w) (s : Slice w ref start xs) (found : memchr xs c = some i)
    (live : Realizes h ids mid) (moved : Agrees h (movePlan ok s i).final ids mid)
    (kept : Mem.unchanged_on (Transfer.outside m (ids ref.id) start (remaining i)) m mid)
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids ref.id) start))
    (cut : PTree.get (tempId 1) le = some (intValue .u64 (i.val+1 : Nat)))
    (len : PTree.get (tempId 3) le = some (intValue .u64 (remaining i))) :
    Executes standard (cost ((i.val+1)*6+33) 20) (i.val+1)
      xi ge fn k e le mid clear (post ref start xs c w ids m) := by
  apply StatementCost.setThenPeak (t := ⟨fun _ => (i.val+1)*6+30⟩) (temp_exact (intType .u64) len)
  apply Record.stageClear ((i.val+1)*6+21) s i
    ((PTree.gso _ _ (by decide : tempId 0 ≠ tempId 5)).trans root)
    ((PTree.gso _ _ (by decide : tempId 1 ≠ tempId 5)).trans cut)
    ((PTree.gso _ _ (by decide : tempId 3 ≠ tempId 5)).trans len) (PTree.gss _ _ _)
  intro l count dst zero saved
  let p := movePlan ok s i
  let q := clearPlan s i p.final
  have called := links.fill.2 (dst := ref) q.fits (p.final_valid ok) live moved xi ge 0 (by decide)
  dsimp only [Writer.ExecutesCall] at called
  have args : ExactArgs ge e l mid [RecordClient.root,needle,Transfer.extent]
      [voidPtr,intType .s32,intType .u64]
      [ptrValue byte (ids ref.id) (start+remaining i),intValue .s32 0,intValue .u64 (i.val+1 : Nat)] :=
    .cons (temp_exact _ dst) rfl (.cons (temp_exact _ zero) rfl (.cons (temp_exact _ count) rfl .nil))
  apply reprice (r := i.val+1) (t := ⟨fun n => 1+(n*6+19+1)⟩) (a := ⟨fun _ => 20⟩)
    _ (by change 1+((i.val+1)*6+19+1) ≤ (i.val+1)*6+21; omega) (Nat.le_refl _)
  apply Executes.call (standard_tick _) links.fillAt args called
  rintro _ _ after ⟨rfl,_,world,known,untouched⟩
  refine ⟨rfl,⟨world,Record.frame (partition i) kept untouched,q.final,known,?_⟩,?_⟩
  · rw [found]
    exact hit ok s found (mid := p.final) rfl rfl
  · rw [found]
    exact saved

private theorem updateCall (links : Links ge e searchFn moveFn fillFn)
    (ok : ValidContents h w) (s : Slice w ref start xs) (found : memchr xs c = some i)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids ref.id) start))
    (count : PTree.get (tempId 3) le = some (intValue .u64 n)) :
    Executes standard (cost (12*n+77) 24) n xi ge fn k e (Copy.remaining le (tempId 1) i.val)
      m update (post ref start xs c w ids m) := by
  apply Record.stageMove (12*n+68) s i root count
  intro l dst cut len src
  let p := movePlan ok s i
  have called := links.move.2 (dst := ref) p.fits ok world agree xi ge (suffix_slice s i)
  dsimp only [Writer.ExecutesCall] at called
  have args : ExactArgs ge e l m [RecordClient.root,suffixPtr,Transfer.extent]
      [voidPtr,voidPtr,intType .u64] [ptrValue byte (ids ref.id) start,
      ptrValue byte (ids ref.id) (start+(i.val+1)),intValue .u64 (remaining i)] :=
    .cons (temp_exact _ dst) rfl (.cons (temp_exact _ src) rfl (.cons (temp_exact _ len) rfl .nil))
  let t := 12*remaining i+31
  let u := (i.val+1)*6+33
  have budget : t+u+4 ≤ 12*n+68 := by
    have := partition i
    unfold t u
    omega
  apply reprice (n := n) (u := ⟨fun _ => 12*n+68⟩) (r := n) (t := ⟨fun _ => t+u+4⟩) (a := ⟨fun _ => max 24 20⟩) _ budget (Nat.le_refl _)
  rw [← forwardCost ⟨fun _ => t⟩ ⟨fun _ => u⟩ ⟨fun _ => 24⟩ ⟨fun _ => 20⟩]
  apply Executes.seq (standard_tick n) (P := fun tr out mid =>
    tr = E0 ∧ out = l ∧ Writer.effect p ids m mid)
  · apply reprice (n := n) (u := ⟨fun _ => 1+(t+1)⟩) (r := remaining i) (t := ⟨fun j => 1+(12*j+31+1)⟩) (a := ⟨fun _ => 24⟩)
      _ (Nat.le_refl _) (Nat.le_refl _)
    exact Executes.call (standard_tick _) links.moveAt args called
      (fun _ _ _ answer => ⟨answer.1,rfl,answer.2.2⟩)
  · rintro _ _ mid ⟨rfl,rfl,live,known,kept⟩
    exact reprice (clearCall links ok s found live known kept dst cut len)
      (Nat.le_refl _) (Nat.le_refl _)

private theorem locateExact (s : Slice w ref start xs) (world : Realizes h ids m)
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids ref.id) start))
    (count : PTree.get (tempId 3) le = some (intValue .u64 n))
    (saved : PTree.get (tempId 6) le = some (ptrValue byte (ids ref.id) (start+i.val)))
    (j : Fin n) :
    ExactValue ge e (Copy.remaining le (tempId 1) j.val) m locate
      (intValue .s32 (truthInt (MoveDirection.probe ref (start+i.val) ref start j).isSome)) := by
  have same : (MoveDirection.probe ref (start+i.val) ref start j).isSome =
      decide ((ref.id,start+i.val) = (ref.id,start+j.val)) := by
    unfold MoveDirection.probe
    split <;> simp_all only [Option.isSome_some,Option.isSome_none,decide_true,decide_false]
  rw [same]
  have := s.1
  exact equal_address (dst := ref) (src := ref) world (by omega) (by omega) rfl rfl
    (cast_exact (ptrType byte) (temp_exact voidPtr
      ((PTree.gso _ _ (by decide : tempId 6 ≠ tempId 1)).trans saved)) rfl)
    (Transfer.address_exact ref s.1 false j count root (by decide) (by decide))

private theorem use (links : Links ge e searchFn moveFn fillFn)
    (ok : ValidContents h w) (s : Slice w ref start xs)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids ref.id) start))
    (count : PTree.get (tempId 3) le = some (intValue .u64 n))
    (saved : PTree.get (tempId 6) le = some (LibcBuffer.address (ids ref.id) start (memchr xs c))) :
    Executes standard (costs ⟨fun n => 18*n+90⟩ ⟨fun _ => 24⟩ CResource.zero)
      n xi ge fn k e le m useResult (post ref start xs c w ids m) := by
  let arm := ScanBranch.hitCode (tempId 1) Transfer.extent locate update Record.onMiss
  let P := fun tr last => ∃ l after, last = state.State fn .Sskip k e l after ∧
    post ref start xs c w ids m tr l after
  cases found : memchr xs c with
  | none =>
    rw [found] at saved
    apply reprice (n := n) (r := n) (t := ⟨fun _ => 2⟩) (a := CResource.zero)
      _ (by change 2 ≤ 18*n+90; omega) (Nat.zero_le _)
    apply Tick.prepend (P := P) (right := pureCosts) (standard_tick n)
      ((GuardedRead.null_test (ge := ge) (e := e) (m := m) saved).step_if rfl
        (by decide) xi fn Record.onMiss arm k) rfl
    refine Executes.set (temp_exact (intType .u64) count) (standard_tick n _ _ rfl)
      (Q := post ref start xs c w ids m)
      ⟨rfl,⟨world,Mem.unchanged_on_refl _ _,w,agree,?_⟩,?_⟩
    · rw [found]
      exact miss ok s found
    · rw [found]
      exact PTree.gss _ _ _
  | some i =>
    rw [found] at saved
    have flag := GuardedRead.hit_test (ge := ge) (e := e)
      (b := ids ref.id) (i := start+i.val) saved (world.weak_valid ref (by have := s.1; omega))
    apply reprice (n := n) (r := n)
      (t := ⟨fun j => 1+(1+(6*j+9+(1+(1+(12*n+77)))))⟩) (a := ⟨fun _ => 24⟩)
      _ (by change 1+(1+(6*n+9+(1+(1+(12*n+77))))) ≤ 18*n+90; omega) (Nat.le_refl _)
    apply Tick.prepend (P := P) (right := ScanBranch.cost (cost (12*n+77) 24)) (standard_tick n)
      (flag.step_if rfl (by decide) xi fn Record.onMiss arm k) rfl
    exact ScanBranch.runHit (LeanC.RecordClient.locate_visits ref start i) s.length
      (yes := update) (no := Record.onMiss) (extent := Transfer.extent) (probe := locate)
      (post := post ref start xs c w ids m) rfl rfl
      (fun _ _ => temp_exact _ ((PTree.gso _ _ (by decide : tempId 3 ≠ tempId 1)).trans count))
      (fun j _ => locateExact (i := i) s world root count saved j)
      (updateCall links ok s found world agree root count)

private def result (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : Bytes n)
    (c : Int) (ids : Blocks) (m : mem) : ReturnPost := fun tr v after =>
  tr = E0 ∧ v = LibcBuffer.address (ids ref.id) start (memchr xs c) ∧
  Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after

private theorem searchReturns (provider : Traversal.search.Implements searchFn)
    (ok : ValidContents h w) (s : Slice w ref start xs) (arg : InRange .s32 c)
    (world : Realizes h ids m) (agree : Agrees h w ids m) :
    Returns standard SearchBinding.Callee.calleeCost n xi ge (.Internal searchFn)
      [ptrValue byte (ids ref.id) start,intValue .s32 c,intValue .u64 n] m
      (result ref start xs c ids m) := by
  intro k resume
  have run := provider.2 ge ref xs s.1 (s.range ok) arg world
    (SearchBinding.slice_agrees s agree) xi k resume
  rw [ptrValue, show offset byte start = start from Nat.mul_one _]
  apply Total.weaken run
  rintro log last ⟨after,eq,silent,_,cost,same⟩
  exact ⟨⟨_,after,eq,silent,rfl,same⟩,standard_iff.mpr
    (cost.relax (Nat.add_le_add_right (Scan.steps_le _) 2) (Nat.le_refl _) (Nat.le_refl _))⟩

theorem execute (links : Links ge e searchFn moveFn fillFn)
    (ok : ValidContents h w) (s : Slice w ref start xs) (arg : InRange .s32 c)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids ref.id) start))
    (needle : PTree.get (tempId 2) le = some (intValue .s32 c))
    (count : PTree.get (tempId 3) le = some (intValue .u64 n)) :
    Executes standard (costs ⟨fun n => 24*n+101⟩ ⟨fun _ => 24⟩ CResource.zero)
      n xi ge fn k e le m code (post ref start xs c w ids m) := by
  have args : ExactArgs ge e le m [RecordClient.root,RecordClient.needle,Transfer.extent]
      [voidPtr,intType .s32,intType .u64]
      [ptrValue byte (ids ref.id) start,intValue .s32 c,intValue .u64 n] :=
    .cons (temp_exact _ root) rfl (.cons (temp_exact _ needle) rfl
      (.cons (temp_exact _ count) rfl .nil))
  have price := forwardCost ⟨fun j => 6*j+7⟩ ⟨fun j => 18*j+90⟩
    ⟨fun _ => 20⟩ ⟨fun _ => 24⟩
  rw [show (fun j => 6*j+7+(18*j+90)+4) = (fun j => 24*j+101) by funext j; omega] at price
  change _ = costs ⟨fun n => 24*n+101⟩ ⟨fun _ => 24⟩ CResource.zero at price
  rw [← price]
  apply Saved.bind (tempId 6) (P := result ref start xs c ids m)
    (Executes.call (standard_tick _) links.searchAt args
      (searchReturns links.search ok s arg world agree) (fun _ _ _ done => ⟨_,rfl,done⟩))
  rintro _ _ mid ⟨rfl,rfl,kept⟩ saved
  apply Total.weaken (use links ok s (world.unchanged kept) (Agrees.unchanged agree kept)
    ((PTree.gso _ _ (by decide : tempId 0 ≠ tempId 6)).trans root)
    ((PTree.gso _ _ (by decide : tempId 3 ≠ tempId 6)).trans count) saved)
  rintro _ _ ⟨⟨out,after,rfl,silent,⟨live,outside,known⟩,res⟩,paid⟩
  refine ⟨⟨_,after,rfl,silent,⟨live,Mem.unchanged_on_trans _ _ mid _ ?_ ?_,known⟩,res⟩,paid⟩
  · exact Mem.unchanged_on_implies _ _ _ _ kept (fun _ _ h _ => h.1)
  · exact Mem.unchanged_on_implies _ _ _ _ outside (fun b _ h _ =>
      ⟨Mem.valid_block_unchanged_on _ _ _ b kept h.1,h.2⟩)

def bounds := costs ⟨fun n => 24*n+114⟩ ⟨fun _ => 44⟩ CResource.zero

def ExecutesCall (f : function) (ref : CDynamicMemoryBlock h ⟨byte,dn⟩)
    (start : Nat) (xs : Bytes n) (c : Int) (w : Contents)
    (ids : Blocks) (m : mem) (xi : ExternalCalls) (ge : genv) :=
  Returns standard bounds n xi ge (.Internal f)
    [ptrValue byte (ids ref.id) start,intValue .s32 c,intValue .u64 n] m
    (fun tr v after => tr = E0 ∧ v = intValue .u64 (length (memchr xs c)) ∧
      effect ref start xs c w ids m after)

variable {ctx : Nat → LeanC.RecordClient.Local}

/-- A separately verified activation. Its proof is independent of the
callee bodies, the choice of their contexts and the rest of the image. -/
theorem run (paid : LeanC.RecordClient.Ready ctx)
    (links : Links ge empty_env searchFn moveFn fillFn)
    (ok : ValidContents h w) (s : Slice w ref start xs) (arg : InRange .s32 c)
    (world : Realizes h ids m) (agree : Agrees h w ids m) (xi : ExternalCalls) :
    ExecutesCall (definition paid) ref start xs c w ids m xi ge := by
  let base := Binding.address (tempId 7) .Tvoid (ids ref.id) (sizeWord (offset byte start))
  let target := Binding.mk (tempId 8) (.integer (.fixed .s32)) c arg
  let len := Binding.mk (tempId 9) (.integer (.fixed .u64)) n s.length
  let ps := [base,target,len]
  have unique : (ps.map Binding.id).Nodup := by
    change [tempId 7,tempId 8,tempId 9].Nodup
    decide
  obtain ⟨e,before,mid,after,frame⟩ := frame_exists ge m unique
  have visible (j : Nat) (absent : Static.poolId 0 j ∉ (formals ps).map Prod.fst) :
      PTree.get (Static.poolId 0 j) e = none :=
    (frame_lookup frame.alloc absent).trans (PTree.gempty ..)
  have active : Links ge e searchFn moveFn fillFn := by
    refine ⟨links.search,links.move,links.fill,
      ⟨links.searchAt.1,visible 1 ?_,links.searchAt.2.2⟩,
      ⟨links.moveAt.1,visible 4 ?_,links.moveAt.2.2⟩,
      ⟨links.fillAt.1,visible 2 ?_,links.fillAt.2.2⟩⟩
    all_goals change _ ∉ [tempId 7,tempId 8,tempId 9]; decide
  have parent := frame.entry_preserves
  unfold ExecutesCall definition bounds
  rw [show params = formals ps from rfl]
  apply frame.returnAfterWithTemps temps
    (t := ⟨fun n => 24*n+110⟩) (peak := ⟨fun _ => 24⟩)
  intro f k
  let l := create_undef_temps temps
  let first := PTree.set (tempId 0) base.datum l
  let second := PTree.set (tempId 2) target.datum first
  let init := PTree.set (tempId 3) len.datum second
  have root : PTree.get (tempId 0) init = some base.datum :=
    (PTree.gso _ _ (by decide : tempId 0 ≠ tempId 3)).trans
      ((PTree.gso _ _ (by decide : tempId 0 ≠ tempId 2)).trans (PTree.gss _ _ _))
  have needle : PTree.get (tempId 2) init = some target.datum :=
    (PTree.gso _ _ (by decide : tempId 2 ≠ tempId 3)).trans (PTree.gss _ _ _)
  have body := execute (fn := f) (k := k) (xi := xi) active ok s arg (world.unchanged parent)
    (Agrees.unchanged agree parent) root needle (PTree.gss _ _ _)
  have staged := StatementCost.setThenPeak (dst := tempId 3)
    (frame.bound.read (a := len) (.tail _ (.tail _ (.head _))) second) body
  have staged' := StatementCost.setThenPeak (dst := tempId 2)
    (frame.bound.read (a := target) (.tail _ (.head _)) first) staged
  have full := StatementCost.setThenPeak (dst := tempId 0)
    (cast_exact (ptrType byte) (frame.bound.read (a := base) (.head _) l) rfl) staged'
  apply Total.weaken full
  rintro _ _ ⟨⟨out,changed,rfl,silent,⟨live,outside,y,known,res⟩,held⟩,budget⟩
  refine ⟨⟨_,changed,rfl,silent,?_,?_,_,temp_exact _ held,rfl⟩,budget⟩
  · apply Mem.unchanged_on_implies _ _ _ _ outside
    intro blk j localBlock valid
    exact ⟨valid,.inl (fun same => localBlock (same.symm ▸ world.valid _ ref.id_lt_next))⟩
  · intro final kept
    refine ⟨live.kept kept world.valid,
      Mem.unchanged_on_trans _ _ changed _ (Mem.unchanged_on_trans _ _ mid _ ?_ ?_) ?_,
      y,Agrees.kept known kept (fun j lt _ => world.valid j lt),res⟩
    · exact Mem.unchanged_on_implies _ _ _ _ parent (fun _ _ z _ => z.1)
    · exact Mem.unchanged_on_implies _ _ _ _ outside (fun b _ z _ =>
        ⟨Mem.valid_block_unchanged_on _ _ _ b parent z.1,z.2⟩)
    · exact Mem.unchanged_on_implies _ _ _ _ kept (fun _ _ z _ => z.1)

end LeanC.Native.RecordClient
