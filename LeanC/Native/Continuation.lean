import LeanC.Native.PointerBinding
import LeanC.Contract.ContinuationSource

/-! Lower a sequence of saved applications. Each invocation evaluates
the actual argument terms in the current memory. The saved destination
and the load through it must both survive until the final branch. -/
namespace LeanC
open LeanC.Native LeanC.Native.Resource LeanC.Native.Parameters LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Heap LeanC.LibcScan
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Events (E0 trace)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {ge : genv} {env : Clight.env} {le : temp_env} {m mid after : mem}

open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Integers

/-- Re-read a formal after a computation which may write old objects. -/
theorem Native.Parameters.Frame.readAfter {ps : List Binding} {initial before released : mem}
    (f : Frame ge ps initial env before m released) {a : Binding} (member : a ∈ ps)
    (same : Mem.unchanged_on (fun b _ => ¬Mem.valid_block initial b) m after) (le : temp_env) :
    ExactValue ge env le after (localPlace a.id a.type) a.datum := by
  obtain ⟨_,lookup,load⟩ := f.bound.reads _ member
  obtain ⟨n,_,rfl⟩ := allocated_index f.alloc (by rw [names]; exact f.unique) lookup
  exact read_exact (exact_local _ _ _ _ lookup)
    (.deref_loc_value _ _ (a.mode ge) (Mem.load_unchanged_on _ _ _ _ _ _ _ same
      (fun _ _ => frame_fresh initial n) load))

variable {n start : Nat} {h : CHeap scalarTarget} {count : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩} {xs : Bytes n}
    {ids : Blocks} {needle : Int} {a : trace} {v : val}

/-- A successful load already identifies a valid block. No second
search proof, re-scan, or reconstruction of a slice is needed. -/
theorem Native.SearchBinding.Callee.stable (got : SearchBinding.Callee.result ref xs ids start needle m a v mid)
    (same : Mem.unchanged_on (fun b _ => Mem.valid_block mid b) mid after) :
    SearchBinding.Callee.result ref xs ids start needle m a v after := by
  have frame := got.2.2.1
  refine ⟨got.1,got.2.1,Mem.unchanged_on_trans _ _ _ _ frame
    (Mem.unchanged_on_implies _ _ _ _ same fun _ _ valid _ =>
      Mem.valid_block_unchanged_on _ _ _ _ frame valid),got.2.2.2.1,?_⟩
  intro hit
  have loaded := got.2.2.2.2 hit
  cases v <;> try cases loaded
  exact Mem.load_unchanged_on _ _ _ _ _ _ _ same
    (fun i hi => Mem.perm_valid_block _ _ _ _ _
      ((Mem.load_valid_access _ _ _ _ _ loaded).1 i hi)) loaded

/-- A caller uses the same resolved function for the typed call and its
behavioral promise. The promise can hide the implementation entirely. -/
def Native.Provides (ge : genv) (e : Clight.env) (id : ident)
    (params : List Ctypes.type) (ret : Ctypes.type) (promise : function → Prop) :=
  ∃ fn, Resolves ge e id (.Internal fn) params ret ∧ promise fn

def Native.SearchBinding.Callee.Spec (ge : genv) (fn : function) :=
  ∀ {h : CHeap scalarTarget} {count : Int} {n start : Nat} {ids : Blocks} {m : mem} {x : Int}
    (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (xs : Bytes n),
    start+n ≤ count.toNat → (∀ i, InRange .u8 (xs i)) → InRange .s32 x →
    Realizes h ids m → Agrees h (LibcBuffer.contents ref xs start) ids m →
    ∀ xi, Returns standard calleeCost n xi ge (.Internal fn)
      (LibcFunction.arguments (ids ref.id) start n x) m (result ref xs ids start x m)

def Native.SearchBinding.Provided (slot : Nat) (ge : genv) :=
  Provides ge empty_env (Static.poolId 0 slot) (LibcFunction.params.map Prod.snd) voidPtr
    (Callee.Spec ge)

theorem Native.SearchBinding.Linked.provides {slot : Nat} {ctx : Nat → ScopedDraft LibcMemchr.slots}
    {paid : LibcFunction.Ready ctx} (link : Linked slot paid ge) : Provided slot ge :=
  ⟨_,link,fun ref xs => Callee.returnsAt ref xs paid ge⟩

def Native.Heap.WriteThrough.Forwards (d : ScalarDecl) (domain : Int → Prop)
    (ge : genv) (fn : function) :=
  ∀ {h : CHeap scalarTarget} {count z : Int} {ids : Blocks} {m : mem} {w : Contents},
    Realizes h ids m → Agrees h w ids m →
    ∀ (ref : CDynamicMemoryBlock h ⟨d,count⟩) (cell : Fin count.toNat), scalarRange d.kind z →
    domain z → ∀ n xi, Returns standard (storeFrameCosts (bytes d)) n xi ge (.Internal fn)
      [ptrValue d (ids ref.id) cell.val,scalarDatum d.kind z] m
      (fun tr v after => tr = E0 ∧ v = scalarDatum d.kind z ∧ Effect ids ref cell w z m after)

/-- Specialize the provider's own lowering by the selected source
contract. This is the only step that needs the writer's expression. -/
theorem Native.Heap.WriteThrough.Selection.forwards {d : ScalarDecl} (choice : Selection d)
    (ge : genv) : Forwards d choice.domain ge choice.body.implementation := by
  intro h count z ids m w world agree ref cell range allowed n xi k contEq
  have same := Rhs.Meets.result ref cell choice.verified range allowed
  apply Total.weaken (choice.body.lowering world agree ref cell range n xi ge k contEq)
  rintro log last ⟨⟨v,after,eq,silent,valEq,effect,_⟩,paid⟩
  rw [same] at valEq effect
  exact ⟨⟨v,after,eq,silent,valEq,effect⟩,paid⟩

namespace LocalBinding.Pointer
open Native.SearchBinding
variable {b : Pointer} {s t : List Type} {first latest : Ref s} {more : Locals s t}
    {last : CExpr (ScopedDraft t) CInt32Type}

def formalSlot (base : Nat) (b : Pointer) (i : Nat) (k : IntKind) :=
  localPlace (formalId base (i - b.globals.length)) (intType k)

def Request.operands (r : Request b s) (base : Nat) : List expr :=
  [localPlace (formalId base 0) voidPtr,lowerIntegerWith (formalSlot base b) r.key.tree,
    lowerIntegerWith (formalSlot base b) r.count.tree]

def frame (base : Nat) (block : CompCert4Lean.Common.Values.block) (start : Nat)
    {x : Int} {n : Nat} (arg : InRange .s32 x) (len : InRange .u64 n) :=
  (LibcFunction.bindings block start arg len).mapIdx (SearchBinding.rename base)

/-- The argument proof uses only the incoming bindings after transport
through the actual post-memory of earlier calls. -/
theorem argument_exact {base : Nat} {initial before released : mem}
    {block : CompCert4Lean.Common.Values.block}
    {arg : InRange .s32 needle} {len : InRange .u64 n}
    (bound : Frame ge (frame base block start arg len) initial env before m released)
    (same : Mem.unchanged_on (fun b _ => ¬Mem.valid_block initial b) m after)
    {k : IntKind} {term : IntegerTerm (ScopedDraft s) (.fixed k)} {x : Int}
    (ev : term.Evaluates (b.inputs n needle) x) :
    ExactValue ge env le after (lowerIntegerWith (formalSlot base b) term.tree) (intValue k x) := by
  have typed (i k) : typeof (formalSlot base b i k) = intType k := rfl
  have matching (i k x) (eq : b.inputs n needle i = some (k,x)) :
      ExactValue ge env le after (formalSlot base b i k) (intValue k x) := by
    unfold inputs at eq
    split at eq
    · rename_i pos
      subst i
      cases eq
      rw [formalSlot,Nat.add_sub_cancel_left]
      exact bound.readAfter (a := .mk (formalId base 1) (.integer (.fixed .s32)) needle arg)
        (.tail _ (.head _)) same le
    · split at eq
      · rename_i pos
        subst i
        cases eq
        rw [formalSlot,Nat.add_sub_cancel_left]
        exact bound.readAfter (a := .mk (formalId base 2) (.integer (.fixed .u64)) n len)
          (.tail _ (.tail _ (.head _))) same le
      · contradiction
  exact integer_exact_with ev typed matching

theorem Request.exact (r : Request b s) {base : Nat} {initial before released : mem}
    {block : CompCert4Lean.Common.Values.block}
    {arg : InRange .s32 needle} {len : InRange .u64 n}
    (bound : Frame ge (frame base block start arg len) initial env before m released)
    (same : Mem.unchanged_on (fun b _ => ¬Mem.valid_block initial b) m after)
    (fits : InRange .u64 (r.size n)) :
    ExactArgs ge env le after (r.operands base) (LibcFunction.params.map Prod.snd)
      (LibcFunction.arguments block start (r.size n) (r.needle n needle)) := by
  have typed (i k) : typeof (formalSlot base b i k) = intType k := rfl
  obtain ⟨key,number⟩ := r.arguments n needle len arg fits
  refine ExactArgs.cons (bound.readAfter (a := .address (formalId base 0) .Tvoid block (sizeWord start))
    (.head _) same le) rfl (.cons (argument_exact bound same key) ?_
      (.cons (argument_exact bound same number) ?_ .nil))
  · rw [lowerIntegerWith_type typed,IntegerTerm.tree_kind]
    exact (Binding.mk (formalId base 1) (.integer (.fixed .s32)) _ key.range).self_cast after
  · rw [lowerIntegerWith_type typed,IntegerTerm.tree_kind]
    exact (Binding.mk (formalId base 2) (.integer (.fixed .u64)) _ fits).self_cast after

def Update.operands (u : Update b s) (base : Nat) (p : ident) : List expr :=
  [.Ecast (.Etempvar p voidPtr) (ptrType LibcBuffer.byte),
    lowerIntegerWith (formalSlot base b) u.term.tree]

theorem Update.exact (u : Update b s) {base : Nat} {initial before released : mem}
    {block : CompCert4Lean.Common.Values.block}
    {arg : InRange .s32 needle} {len : InRange .u64 n}
    (bound : Frame ge (frame base block start arg len) initial env before m released)
    (same : Mem.unchanged_on (fun b _ => ¬Mem.valid_block initial b) m after)
    {p : ident} {i : Nat} (held : PTree.get p le = some (ptrValue LibcBuffer.byte block (start+i))) :
    ExactArgs ge env le after (u.operands base p) [ptrType LibcBuffer.byte,scalarExprType LibcBuffer.byte]
      [ptrValue LibcBuffer.byte block (start+i),scalarDatum LibcBuffer.byte.kind (u.value n needle)] := by
  have ev := u.arguments n needle len arg
  have typed (i k) : typeof (formalSlot base b i k) = intType k := rfl
  refine .cons (cast_exact _ (temp_exact voidPtr held) rfl) rfl
    (.cons (argument_exact bound same ev) ?_ .nil)
  rw [lowerIntegerWith_type typed,IntegerTerm.tree_kind]
  exact (Binding.mk p LibcBuffer.byte _ ev.range).self_cast after

namespace Continues

def code (base : Nat) (dst : ident) :
    {s t : List Type} → {a z : Ref s} → {p : Locals s t} →
    {e : CExpr (ScopedDraft t) CInt32Type} → Continues b a z p e → statement
  | _,_,_,_,_,_, .observe first latest hit =>
    .Sifthenelse (Native.GuardedRead.test (tempId latest.toNat))
      (consumeCode b.use (tempId first.toNat) dst) (consumeCode hit (tempId first.toNat) dst)
  | s,_,_,_,_,_, .save r next =>
    withArguments b.ref.toNat (r.operands base) (tempId s.length) (next.code base dst)
  | s,_,_,latest,_,_, .store u next =>
    savedCall (Static.poolId 0 u.provider.toNat) (tempId s.length)
      [ptrType LibcBuffer.byte,scalarExprType LibcBuffer.byte] (scalarExprType LibcBuffer.byte)
      (u.operands base (tempId latest.toNat)) (next.code base dst)

def ticks :
    {s t : List Type} → {a z : Ref s} → {p : Locals s t} →
    {e : CExpr (ScopedDraft t) CInt32Type} → Continues b a z p e → StepCost
  | _,_,_,_,_,_, .observe _ _ hit => ⟨fun _ => 1 + max (consumeSteps b.use) (consumeSteps hit)⟩
  | _,_,_,_,_,_, .save r next => ⟨fun n => 6*r.size n + 7 + next.ticks.val n + 4⟩
  | _,_,_,_,_,_, .store _ next => ⟨fun n => 5 + next.ticks.val n + 4⟩

def peak :
    {s t : List Type} → {a z : Ref s} → {p : Locals s t} →
    {e : CExpr (ScopedDraft t) CInt32Type} → Continues b a z p e → CellCost
  | _,_,_,_,_,_, .observe .. => CResource.zero
  | _,_,_,_,_,_, .save _ next => ⟨fun n => max 20 (next.peak.val n)⟩
  | _,_,_,_,_,_, .store _ next => ⟨fun n => max (WriteThrough.bytes LibcBuffer.byte) (next.peak.val n)⟩

variable {data : Nat → Int} {w : Contents} {arg : InRange .s32 needle} {len : InRange .u64 n}
    {base : Nat} {before : mem} {xi : ExternalCalls} {fn : function} {k : cont} {dst : ident}

def datum (ptr : CompCert4Lean.Common.Values.block) (start : Nat) : Option Nat → val
  | none => Vnullptr
  | some i => ptrValue LibcBuffer.byte ptr (start+i)

theorem address_eq (ptr : CompCert4Lean.Common.Values.block) (start : Nat)
    (xs : Nat → Int) (n : Nat) (x : Int) :
    LibcBuffer.address ptr start (memchr (take xs n) x) = datum ptr start (index xs n x) := by
  unfold index
  cases memchr (take xs n) x <;> rfl

theorem guardHeld {p : ident} {loc : Option Nat}
    (held : PTree.get p le = some (datum (ids ref.id) start loc))
    (live : ∀ i, loc = some i → start+i < count.toNat)
    (world : Realizes h ids mid) :
    ExactValue ge env le mid (Native.GuardedRead.test p) (intValue .s32 (truthInt loc.isNone)) := by
  cases loc with
  | none => exact Native.GuardedRead.null_test held
  | some i => exact Native.GuardedRead.hit_test held (world.weak_valid ref (Nat.le_of_lt (live _ rfl)))

/-- Testing an address uses its generation. Only reading it needs the
original byte, and then only at the saved offset. -/
theorem consumeAfter {initial : Nat → Int} {original : Contents} {p : ident} {post : Post}
    (u : PointerUse) (slice : LibcDifference.Slice original ref start (take initial n))
    (held : PTree.get p le = some (LibcBuffer.address (ids ref.id) start (memchr (take initial n) needle)))
    (world : Realizes h ids mid) (agree : Agrees h w ids mid)
    (same : u = .readByte → Contracts.LiveBinding.SameByte original w ref ref
      (Contracts.GuardedRead.address start (memchr (take initial n) needle)))
    (finish : post E0 (PTree.set dst (intValue .s32 (u.value (take initial n) needle)) le) mid) :
    Executes standard (Resource.costs ⟨fun _ => consumeSteps u⟩ CResource.zero CResource.zero)
      n xi ge fn k env le mid (consumeCode u p dst) post := by
  cases u with
  | isNull =>
    rw [address_eq] at held
    have guard := guardHeld (ge := ge) (env := env) held (index_bound slice needle) world
    simp only [index,Option.isNone_map] at guard
    exact Executes.set guard (standard_tick n _ _ rfl) finish
  | readByte =>
    refine readConsumer p dst (take initial n) needle held ?_ ?_ finish
    · intro miss
      rw [Option.isNone_iff_eq_none.mp miss]; rfl
    · intro hit
      obtain ⟨j,eq⟩ := Option.ne_none_iff_exists'.mp
        (show memchr (take initial n) needle ≠ none from fun e => by rw [e] at hit; contradiction)
      obtain ⟨inside,known⟩ := slice.read_hit eq
      have read := same rfl (start+j.val) (by rw [eq]; rfl)
      obtain ⟨cell,pos,valEq⟩ := read_some.mp (read.trans known)
      have pos' := Int.ofNat_inj.mp pos
      refine ⟨ids ref.id,start+j.val,by rw [eq]; rfl,world.weak_valid ref (by omega),?_,
        convert_range .u8 _⟩
      rw [eq,LibcBuffer.address,ptrValue,Mem.loadv,world.unsigned ref (by omega),pos']
      exact (agree ref cell valEq).load

def WriterLink (b : Pointer) (ge : genv) (env : Clight.env) (slot : Nat) :=
  Provides ge env (Static.poolId 0 slot)
    [ptrType LibcBuffer.byte,scalarExprType LibcBuffer.byte] (scalarExprType LibcBuffer.byte)
    (WriteThrough.Forwards LibcBuffer.byte (b.writers slot).domain ge)

def Writers (b : Pointer) (ge : genv) (env : Clight.env) (p : Locals s t)
    (last : CExpr (ScopedDraft t) CInt32Type) :=
  ∀ slot, slot ≠ b.ref.toNat → b.writerSite slot ∈ p.fold (fun e _ => exprCalls e) List.append (exprCalls last) →
    WriterLink b ge env slot

/-- Protect any region outside the actual write footprint, including
unknown bytes of partially initialized objects. -/
def Outside (ptr : CompCert4Lean.Common.Values.block) (start : Nat)
    (changes : List (Nat × Int)) (p : CompCert4Lean.Common.Values.block) (off : CompCert4Lean.Foundation.Numbers.Rocq.Coq.Z) :=
  ∀ entry ∈ changes, p = ptr → intOfZ off ≠ (start+entry.1 : Nat)

theorem store_keeps {i : Nat} {z : Int} {tail : List (Nat × Int)}
    {cell : Fin count.toNat} (pos : cell.val = start+i)
    (effect : WriteThrough.Effect ids ref cell w z mid after) :
    Mem.unchanged_on (Outside (ids ref.id) start ((i,z)::tail)) mid after := by
  let P := Outside (ids ref.id) start ((i,z)::tail)
  apply Mem.unchanged_on_implies (fun b off => P b off ∧ Mem.valid_block mid b) _ _ _
    (effect.outside _ (fun _ _ h => h.2) ?_) (fun _ _ h valid => ⟨h,valid⟩)
  intro off within inside
  apply inside.1 (i,z) (.head _) rfl
  simp only [offset,show stride LibcBuffer.byte = 1 from rfl,Nat.mul_one] at within
  change (cell.val : Int) ≤ intOfZ off ∧ intOfZ off < (cell.val : Int) + 1 at within
  change intOfZ off = (start+i : Nat)
  omega


theorem retained {p : Ref s} {v new : val}
    (old : PTree.get (tempId p.toNat) le = some v) :
    PTree.get (tempId p.toNat) (PTree.set (tempId s.length) new le) = some v := by
  have apart : tempId p.toNat ≠ tempId s.length :=
    fun eq => Nat.ne_of_lt (distinct (α := Traversal.VoidPtr) p) (tempId_injective eq)
  exact (PTree.gso _ _ apart).trans old

theorem execute (q : Continues b first latest more last)
    {initial released : mem} {original : Contents} {xs : Nat → Int} {loc : Option Nat}
    {search : function} (searches : Callee.Spec ge search)
    (link : Resolves ge env (Static.poolId 0 b.ref.toNat) (.Internal search)
      (LibcFunction.params.map Prod.snd) voidPtr)
    (writers : Writers b ge env more last)
    (slice : LibcDifference.Slice original ref start (take xs n))
    (valid : ValidContents h w)
    (full : LibcDifference.Slice w ref start (take data (q.extent n)))
    (bound : Frame ge (frame base (ids ref.id) start arg len) initial env before m released)
    (old : Mem.valid_block initial (ids ref.id))
    (locals : Mem.unchanged_on (fun p _ => ¬Mem.valid_block initial p) m mid)
    (world : Realizes h ids mid) (agree : Agrees h w ids mid)
    (held : PTree.get (tempId first.toNat) le =
      some (LibcBuffer.address (ids ref.id) start (memchr (take xs n) needle)))
    (current : PTree.get (tempId latest.toNat) le = some (datum (ids ref.id) start loc))
    (live : ∀ i, loc = some i → start+i < count.toNat)
    (enabled : (q.outcome n needle data loc).enabled)
    (keep : (q.outcome n needle data loc).use = .readByte →
      Contracts.LiveBinding.SameByte original
        (applyWrites w ref.id start (q.outcome n needle data loc).changes)
        ref ref (Contracts.GuardedRead.address start (memchr (take xs n) needle))) :
    let out := q.outcome n needle data loc
    Executes standard (Resource.costs q.ticks q.peak CResource.zero) n xi ge fn k env le mid
      (q.code base dst) (fun tr temps final =>
        tr = E0 ∧ Mem.unchanged_on (Outside (ids ref.id) start out.changes) mid final ∧
        Realizes h ids final ∧ Agrees h (applyWrites w ref.id start out.changes) ids final ∧
        PTree.get dst temps = some (intValue .s32 (out.use.value (take xs n) needle))) := by
  induction q generalizing le mid k loc w data with
  | observe first latest hit =>
    intro out
    have guard := guardHeld (ge := ge) (env := env) current live world
    have range : InRange .s32 (truthInt loc.isNone) := by cases h : loc.isNone <;> decide
    refine Executes.selected (extras := .nil) (guardCost := .nil) (yesCost := .nil) (noCost := .nil)
      (y := Resource.costs ⟨fun _ => consumeSteps b.use⟩ CResource.zero CResource.zero)
      (n := Resource.costs ⟨fun _ => consumeSteps hit⟩ CResource.zero CResource.zero) (limit := 1)
      (.next (guard.step_if rfl range xi fn _ _ k) rfl (.done _)) (Nat.le_refl 1) ?_ ?_
    · intro nz
      have eq : loc.isNone = true := by cases h : loc.isNone <;> simp [h,truthInt] at nz ⊢
      simp only [out,outcome,eq,ite_true] at keep ⊢
      exact consumeAfter b.use slice held world agree keep
        ⟨rfl,Mem.unchanged_on_refl _ _,world,agree,PTree.gss ..⟩
    · intro zero
      have eq : loc.isNone = false := by cases h : loc.isNone <;> simp [h,truthInt] at zero ⊢
      simp only [out,outcome,eq,Bool.false_eq_true,ite_false] at keep ⊢
      exact consumeAfter hit slice held world agree keep
        ⟨rfl,Mem.unchanged_on_refl _ _,world,agree,PTree.gss ..⟩
  | @save s t first latest more last r next ih =>
    intro out
    have part := restrict full (show r.size n ≤ max (r.size n) (next.extent n) from Nat.le_max_left _ _)
    have rest := restrict full (show next.extent n ≤ max (r.size n) (next.extent n) from Nat.le_max_right _ _)
    have arg' := (r.arguments n needle len arg part.length).1.range
    have body := searches ref _ part.1 (part.range valid) arg'
      world (slice_agrees part agree) xi
    have sized : Returns standard (Resource.costs ⟨fun j => 6*r.size j + 7⟩ ⟨fun _ => 20⟩ CResource.zero)
        n xi ge (.Internal search)
        (LibcFunction.arguments (ids ref.id) start (r.size n) (r.needle n needle)) mid
        (Callee.result ref (take data (r.size n)) ids start (r.needle n needle) mid) :=
      fun k h => Total.weaken (body k h) fun _ _ done => ⟨done.1,done.2⟩
    have args := r.exact (le := le) bound locals part.length
    simp only [code,withArguments,savedCall,ticks,peak]
    erw [← forwardCost ⟨fun j => 6*r.size j + 7⟩ next.ticks ⟨fun _ => 20⟩ next.peak]
    apply Saved.bind (tempId s.length) (P := Callee.result ref (take data (r.size n)) ids start
      (r.needle n needle) mid)
      (Executes.call (standard_tick _) link args sized (fun _ _ _ done => ⟨_,rfl,done⟩))
    intro tr value changed result saved
    have quiet := result.1
    have eq := result.2.1.trans (address_eq _ _ _ _ _)
    subst tr
    have same := result.2.2.1
    have later : Writers b ge env more last :=
      fun slot ne member => writers slot ne (List.mem_append_right _ member)
    have step := ih (k := k) later valid rest
      (Mem.unchanged_on_trans _ _ _ _ locals (Mem.unchanged_on_implies _ _ _ _ same fun _ _ _ v => v))
      (world.unchanged same) (agree.unchanged same) (retained (s := s) (new := value) held)
      (saved.trans (congrArg some eq)) (index_bound part _) enabled keep
    apply Total.weaken step
    rintro log last ⟨⟨temps,final,hit,quiet,kept,morePost⟩,paid⟩
    exact ⟨⟨_,_,hit,quiet,Mem.unchanged_on_trans _ _ changed _
      (Mem.unchanged_on_implies _ _ _ _ same fun _ _ _ v => v) kept,morePost⟩,paid⟩
  | @store s t first latest more last u next ih =>
    cases loc with
    | none => exact False.elim enabled
    | some i =>
      intro out
      let cell : Fin count.toNat := ⟨start+i,live _ rfl⟩
      let z := u.value n needle
      have range := (u.arguments n needle len arg).range
      have args := u.exact (i := i) bound locals current
      obtain ⟨writer,resolve,forwards⟩ := writers u.provider.toNat u.distinct
        (List.mem_append_left _ (by change _ ∈ exprCalls (u.call latest); rw [(u.inventory latest).1]; exact .head _))
      have invoke := forwards world agree ref cell range (u.admitted n needle len arg) n xi
      simp only [code,savedCall,ticks,peak]
      erw [← forwardCost ⟨fun _ => 5⟩ next.ticks ⟨fun _ => WriteThrough.bytes LibcBuffer.byte⟩ next.peak]
      apply Saved.bind (tempId s.length)
        (P := fun tr v after => tr = E0 ∧ v = scalarDatum LibcBuffer.byte.kind z ∧
          WriteThrough.Effect ids ref cell w z mid after)
        (Executes.call (standard_tick _) resolve args invoke (fun _ _ _ done => ⟨_,rfl,done⟩))
      rintro _ v changed ⟨rfl,_,effect⟩ _
      have same := store_keeps (tail := (next.outcome n needle (replace data i z) (some i)).changes)
        (i := i) (start := start) rfl effect
      have later : Writers b ge env more last :=
        fun slot ne member => writers slot ne (List.mem_append_right _ member)
      have frameKept := Mem.unchanged_on_trans _ _ _ changed locals
        (Mem.unchanged_on_implies _ _ _ _ same (by
          intro ptr off fresh _ entry _ eq; subst ptr; exact False.elim (fresh old)))
      have step := ih (k := k) later (ValidContents.write valid ref cell range)
        (updated full cell (j := i) rfl z) frameKept effect.world effect.agree
        (retained (s := s) (new := v) held) (retained (s := s) current) live enabled keep
      apply Total.weaken step
      rintro log last ⟨⟨temps,final,hit,quiet,kept,morePost⟩,paid⟩
      refine ⟨⟨_,_,hit,quiet,Mem.unchanged_on_trans _ _ changed _ same ?_,morePost⟩,paid⟩
      exact Mem.unchanged_on_implies _ _ _ _ kept (fun ptr off protect _ entry used =>
        protect entry (.tail _ used))

end Continues
namespace Block
variable (c : Block b) {ctx : Nat → ScopedDraft b.scope}

def destination := tempId c.slots.length
def base := formalBase b.ref.toNat b.savedId c.destination
def lower (_ready : c.Prepared ctx) :=
  caller b.ref.toNat b.savedId c.destination (c.checked.code c.base c.destination)

def cost := Resource.costs ⟨fun n => 6*n+7+c.checked.ticks.val n+8⟩
  ⟨fun n => 20 + max 20 (c.checked.peak.val n)⟩ CResource.zero

variable {data : Nat → Int} {w : Contents}

def Writers (ge : genv) :=
  ∀ slot, slot ≠ b.ref.toNat → b.writerSite slot ∈ c.body.calls →
    Continues.WriterLink b ge empty_env slot

theorem writer_visible {slot : Nat} (ne : slot ≠ b.ref.toNat)
    (member : b.writerSite slot ∈ c.body.calls) :
    Static.poolId 0 slot ∉ (parameters b.ref.toNat b.savedId c.destination).map Prod.fst := by
  have early : slot < b.globals.length := by
    rcases c.inventory.1 _ member with eq | ok
    · exact False.elim (ne (congrArg CallSite.slot eq))
    · exact ok.2.1
  have grows {s t : List Type} (p : Locals s t) : s.length ≤ t.length := by
    induction p with
    | done => exact Nat.le_refl _
    | save _ _ _ ih => simp only [List.length_append,List.length_singleton] at ih; omega
  have bound := grows c.more
  simp only [scope,Scope,List.length_append,List.length_singleton] at bound
  have apart (i : Nat) : Static.poolId 0 slot ≠ formalId c.base i := by
    intro eq
    have wrong := tempId_injective eq
    unfold base formalBase destination tempId at wrong
    rw [posToNat_posOfNat (by omega)] at wrong
    omega
  change Static.poolId 0 slot ∉ [formalId c.base 0,formalId c.base 1,formalId c.base 2]
  simp [apart]

/-- Unknown bytes outside the written offsets are also preserved. -/
def result (ids : Blocks) (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    (w : Contents) (start : Nat) (data : Nat → Int) (n : Nat) (needle : Int) (initial : mem) :
    ReturnPost := fun tr v final =>
  tr = E0 ∧ v = intValue .s32 (c.answer data n needle) ∧
    Realizes h ids final ∧ Agrees h (c.final w ref.id start data n needle) ids final ∧
    Mem.unchanged_on (fun p i => Mem.valid_block initial p ∧
      Continues.Outside (ids ref.id) start (c.outcome data n needle).changes p i) initial final

theorem execute (ready : c.Prepared ctx)
    (provided : Provided b.ref.toNat ge) (writers : c.Writers ge) (valid : ValidContents h w)
    (full : LibcDifference.Slice w ref start (take data (c.checked.extent n)))
    (arg : InRange .s32 needle) (safe : c.Safe w ref start data n needle)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (xi : ExternalCalls) :
    Returns standard c.cost n xi ge (.Internal (c.lower ready))
      (LibcFunction.arguments (ids ref.id) start n needle) m (c.result ids ref w start data n needle m) := by
  obtain ⟨search,link,searches⟩ := provided
  have slice := restrict full (c.checked.initial_le n)
  let ps := frame c.base (ids ref.id) start arg slice.length
  have unique : (ps.map Binding.id).Nodup := (formalNames b.ref.toNat b.savedId c.destination).1
  have absent : Static.poolId 0 b.ref.toNat ∉ (formals ps).map Prod.fst :=
    (formalNames b.ref.toNat b.savedId c.destination).2.1
  apply forwardReturnWith (ps := ps) (args := ps) (saved := b.savedId) (ret := voidPtr)
    (ty := intType .s32) (read := .Etempvar c.destination (intType .s32))
    (next := c.checked.code c.base c.destination)
    (out := intValue .s32 (c.answer data n needle))
    (P := Callee.result ref (take data n) ids start needle)
    (t := ⟨fun i => 6*i+7⟩) (a := ⟨fun _ => 20⟩)
    (u := c.checked.ticks) (b := c.checked.peak) unique absent (fun _ h => h) link
  · intro entered kept
    exact searches ref _ slice.1 (slice.range valid) arg
      (world.unchanged kept) (slice_agrees slice (agree.unchanged kept)) xi
  · intro e allocated entered released f fn k tr v after done le held
    have quiet := done.1
    subst tr
    have reachable := world.unchanged f.entry_preserves
    have resolved : Resolves ge e (Static.poolId 0 b.ref.toNat)
        (.Internal search) (LibcFunction.params.map Prod.snd) voidPtr :=
      ⟨link.1,(frame_lookup f.alloc absent).trans (PTree.gempty ..),link.2.2⟩
    have links : Continues.Writers b ge e c.more c.last := by
      intro slot ne member
      have here : b.writerSite slot ∈ c.body.calls := List.mem_append_right _ member
      obtain ⟨writer,actual,forwards⟩ := writers slot ne here
      exact ⟨writer,⟨actual.1,(frame_lookup f.alloc (c.writer_visible ne here)).trans
        (PTree.gempty ..),actual.2.2⟩,forwards⟩
    have same := done.2.2.1
    have firstHeld := held.trans (congrArg some done.2.1)
    apply Total.weaken (c.checked.execute (base := c.base) (dst := c.destination)
      (arg := arg) (len := slice.length) (loc := Continues.index data n needle)
      searches resolved links slice valid full f (world.valid _ ref.id_lt_next)
      (Mem.unchanged_on_implies _ _ _ _ same fun _ _ _ v => v)
      (reachable.unchanged same) (Agrees.unchanged (agree.unchanged f.entry_preserves) same)
      firstHeld (firstHeld.trans (congrArg some (Continues.address_eq _ _ _ _ _)))
      (Continues.index_bound slice _) safe.1 safe.2)
    rintro log last ⟨⟨out,final,eq,silent,kept,live,bytes,read⟩,bill⟩
    refine ⟨⟨_,_,eq,silent,?_,?_,_,temp_exact (intType .s32) read,rfl⟩,bill⟩
    · apply Mem.unchanged_on_trans _ _ after _
        (Mem.unchanged_on_implies _ _ _ _ same fun _ _ _ v => v)
      apply Mem.unchanged_on_implies _ _ _ _ kept
      intro ptr off fresh _ entry _ atPtr
      subst ptr
      exact False.elim (fresh (world.valid _ ref.id_lt_next))
    · intro released freed
      refine ⟨live.kept freed world.valid,bytes.kept freed (fun j lt _ => world.valid j lt),?_⟩
      apply Mem.unchanged_on_trans _ _ entered _
        (Mem.unchanged_on_implies _ _ _ _ f.entry_preserves fun _ _ h _ => h.1)
      apply Mem.unchanged_on_trans _ _ after _
        (Mem.unchanged_on_implies _ _ _ _ same fun _ _ _ v => v)
      exact Mem.unchanged_on_trans _ _ final _
        (Mem.unchanged_on_implies _ _ _ _ kept fun _ _ h _ => h.2)
        (Mem.unchanged_on_implies _ _ _ _ freed fun _ _ h _ => h.1)

structure Implements (fn : function) : Prop where
  code : ∃ ctx, ∃ ready : c.Prepared ctx, fn = c.lower ready
  signature : type_of_fundef (.Internal fn) = prototype
  runs : ∀ ge, Provided b.ref.toNat ge → c.Writers ge →
    ∀ {n start : Nat} {data : Nat → Int} {h : CHeap scalarTarget} {count needle : Int}
      {w : Contents} {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
      {ids : Blocks} {m : mem},
    ValidContents h w → LibcDifference.Slice w ref start (take data (c.checked.extent n)) →
    InRange .s32 needle → c.Safe w ref start data n needle → Realizes h ids m → Agrees h w ids m →
    let run := fun log => Contracts.Run.mk () w (c.answer data n needle)
      (c.final w ref.id start data n needle) log
    ∃ log, c.runs w ref start data n needle (run log) ∧
      (c.spec w ref start data n needle).history (run log) ∧
      ∀ xi : ExternalCalls, Returns standard c.cost n xi ge (.Internal fn)
        (LibcFunction.arguments (ids ref.id) start n needle) m (c.result ids ref w start data n needle m)

theorem lowering (ready : c.Prepared ctx) : c.Implements (c.lower ready) := by
  refine ⟨⟨_,ready,rfl⟩,rfl,?_⟩
  intro ge link writers n start data h count needle w ref ids m valid full arg safe world agree
  have source := c.source ready valid full arg safe
  obtain ⟨⟨⟨⟩,init,v,y,log⟩,run,_,entry⟩ := source.covers () w ⟨rfl,valid,arg,full,safe⟩
  change init = w at entry
  subst init
  have post : v = c.answer data n needle ∧ y = c.final w ref.id start data n needle :=
    source.ensures _ run
  obtain ⟨rfl,rfl⟩ := post
  exact ⟨log,run,source.history _ run,c.execute ready link writers valid full arg safe world agree⟩

end Block
end LocalBinding.Pointer
end LeanC
