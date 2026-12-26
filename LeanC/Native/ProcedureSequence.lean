import LeanC.Contract.FillSemantics
import LeanC.Native.RecordClientConsumes
import LeanC.Native.ProcedureFrame

/-! Reuse the execution evidence of two linked providers. The second call
uses the updated prefix of the first, including its returned address
or returned count. The call body contains no provider-specific cases. -/
namespace LeanC.Native.ProcedureSequence
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Heap
open LeanC.Native.Resource LeanC.Native.Parameters
open LeanC.LibcBuffer (byte)
open LeanC.LibcDifference (Slice)
open LeanC.LibcScan (Bytes)
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Values (val)
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- The caller may use a provider's bound at the original extent, even
when the count argument has decreased. These are native execution bounds. -/
structure Spec (route : Procedure.Route) where
  op : LeanC.ProcedureSequence.Semantics
  time : StepCost
  peak : CellCost
  time_mono : ∀ {m n : Nat}, m ≤ n → time.val m ≤ time.val n
  peak_mono : ∀ {m n : Nat}, m ≤ n → peak.val m ≤ peak.val n

variable {route : Procedure.Route}

def record : Spec .count where
  op := LeanC.ProcedureSequence.record
  time := RecordClient.bounds.get .head
  peak := (RecordClient.bounds.get (.tail .head)).peak
  time_mono := by
    intro m n le
    change 24*m+114 ≤ 24*n+114
    omega
  peak_mono := fun _ => Nat.le_refl _

def fill : Spec .address where
  op := LeanC.ProcedureSequence.fill
  time := Writer.ticks .fill
  peak := ⟨fun _ => Writer.bytes .fill⟩
  time_mono := by
    intro m n le
    change m*6+6+13 ≤ n*6+6+13
    omega
  peak_mono := fun _ => Nat.le_refl _

def callCost (a : Spec route) := invocationCost standard pureCosts (costs a.time a.peak CResource.zero)
def bodyCost (a : Spec route) (b : Spec .count) := sequenceCost standard pureCosts (callCost a) (callCost b)
def framed (a : Spec route) (b : Spec .count) := ProcedureFrame.bounds ((bodyCost a b).get .head)
  ((bodyCost a b).get (.tail .head)).peak

theorem bounds_eq (a : Spec route) (b : Spec .count) (n : Nat) :
    ((framed a b).get .head).val n = a.time.val n + b.time.val n + 19 ∧
    ((framed a b).get (.tail .head)).peak.val n = 20 + max (a.peak.val n) (b.peak.val n) := by
  simp [framed, ProcedureFrame.bounds, bodyCost, callCost, invocationCost, standard, sequenceCost,
    pureCosts, oneStepCosts, costs, Rules.seq, RStore.get, CResource.seqCombine, CResource.zero]
  omega

/-- Pure argument expressions are evaluated within the Clight call step.
Their LeanC work and extension charges are derived separately. -/
def Spec.seq (a : Spec route) (b : Spec .count) (p : Procedure.Pair route) : Spec .count where
  op := (a.op.adapt p.before).seq (b.op.adapt p.after)
  time := (framed a b).get .head
  peak := ((framed a b).get (.tail .head)).peak
  time_mono := by
    intro m n le
    rw [(bounds_eq a b m).1,(bounds_eq a b n).1]
    exact Nat.add_le_add_right (Nat.add_le_add (a.time_mono le) (b.time_mono le)) _
  peak_mono := by
    intro m n le
    rw [(bounds_eq a b m).2,(bounds_eq a b n).2]
    have := a.peak_mono le
    have := b.peak_mono le
    omega

/-- Reduce nested calls without unfolding the target resource store. -/
theorem Spec.seq_time (a : Spec route) (b : Spec .count) (p : Procedure.Pair route) (n : Nat) :
    (a.seq b p).time.val n = a.time.val n + b.time.val n + 19 :=
  (bounds_eq a b n).1

theorem Spec.seq_peak (a : Spec route) (b : Spec .count) (p : Procedure.Pair route) (n : Nat) :
    (a.seq b p).peak.val n = 20 + max (a.peak.val n) (b.peak.val n) :=
  (bounds_eq a b n).2

variable {h : CHeap scalarTarget} {dn c : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {w : Contents} {xs : Bytes n}
    {ids : Blocks} {ge : genv} {xi : ExternalCalls} {fn : function} {k : cont}
    {e : env} {le : temp_env} {m : mem} {i : Nat} {a : Spec route} {b : Spec .count} {gs : List Type}

def post (a : Spec route) (ref : CDynamicMemoryBlock h ⟨byte,dn⟩)
    (start : Nat) (xs : Bytes n) (c : Int) (w y : Contents) (len : Nat) : Prop :=
  ∃ log, a.op.runs ref start xs ⟨c,w,len,y,log⟩

/-- The same source slot directs both the result type and the Clight
temporary updated by a call. The address route retains the count. -/
def resultType : Procedure.Route → Ctypes.type
  | .count => intType .u64
  | .address => voidPtr

def prototype (route : Procedure.Route) :=
  Ctypes.type.Tfunction [voidPtr,intType .s32,intType .u64] (resultType route) cc_default

def destination : Procedure.Route → ident
  | .count => tempId 8
  | .address => tempId 6

def binds (route : Procedure.Route) (root : val) (n : Nat) (v : val) (len : Nat) : Prop :=
  match route with
  | .count => v = intValue .u64 len
  | .address => v = root ∧ len = n

def Consumes (ge : genv) (f : function) (a : Spec route) : Prop :=
  ∀ {h : CHeap scalarTarget} {dn c : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {w : Contents} {xs : Bytes n}
    {ids : Blocks} {m : mem}, ValidContents h w → Slice w ref start xs →
    InRange .s32 c → Realizes h ids m → Agrees h w ids m → ∀ xi : ExternalCalls,
      Returns standard (costs a.time a.peak CResource.zero) n xi ge (.Internal f)
        [ptrValue byte (ids ref.id) start,intValue .s32 c,intValue .u64 n] m
        (ProcedureFrame.Result ref start n ids m (post a ref start xs c w)
          (binds route (ptrValue byte (ids ref.id) start) n))

theorem of_record {f : function} (proved : RecordClient.Consumes ge f) :
    Consumes ge f record := by
  intro h dn c start n ref w xs ids m ok s arg live known xi k hk
  apply Total.weaken (proved ok s arg live known xi k hk)
  rintro _ _ ⟨⟨_,after,rfl,silent,rfl,world,kept,y,agree,done⟩,cap⟩
  exact ⟨⟨_,after,rfl,silent,world,kept,y,_,agree,
    ⟨_,LeanC.ProcedureSequence.record_of_post ok s arg done⟩,rfl⟩,cap⟩

/-- A writer supplies the original pointer and establishes the whole
post-state slice, even for a zero-length fill. -/
theorem of_fill {f : function} (proved : Writer.Implements .fill f) :
    Consumes ge f fill := by
  intro h dn c start n ref w xs ids m ok s arg live known xi k hk
  apply Total.weaken (proved.2 (dst := ref) s.1 ok live known xi ge c arg k hk)
  rintro _ _ ⟨⟨_,after,rfl,silent,ret,world,agree,kept⟩,cap⟩
  exact ⟨⟨_,after,rfl,silent,world,kept,_,n,agree,
    ⟨_,LeanC.ProcedureSequence.fill_final ok s arg⟩,ret,rfl⟩,cap⟩

structure Links (ge : genv) (e : env) (i : Nat) (a : Spec route) : Prop where
  witness : ∃ f : function, Resolves ge e (Static.poolId 0 i) (.Internal f)
    [voidPtr,intType .s32,intType .u64] (resultType route) ∧ Consumes ge f a

/-- A stronger provider discharges the caller's behavior requirement
with the same execution, memory frame, source log and native costs. -/
theorem Consumes.refines {f : function} {required : LeanC.ProcedureSequence.Semantics}
    (run : Consumes ge f a) (sub : a.op.Implements required) :
    Consumes (route := route) ge f { a with op := required } := by
  intro h dn c start n ref w xs ids m ok s arg live known xi k hk
  apply Total.weaken (run ok s arg live known xi k hk)
  rintro _ _ ⟨⟨v,after,last,silent,world,kept,y,len,agree,⟨log,done⟩,value⟩,cap⟩
  exact ⟨⟨v,after,last,silent,world,kept,y,len,agree,⟨log,sub done⟩,value⟩,cap⟩

theorem Links.refines {required : LeanC.ProcedureSequence.Semantics}
    (p : Links ge e i a) (sub : a.op.Implements required) :
    Links (route := route) ge e i { a with op := required } := by
  obtain ⟨f,resolved,valid⟩ := p.witness
  exact ⟨f,resolved,Consumes.refines valid sub⟩

theorem Links.visible (p : Links ge empty_env i a)
    (fresh : PTree.get (Static.poolId 0 i) e = none) : Links ge e i a := by
  obtain ⟨f,resolved,valid⟩ := p.witness
  exact ⟨f,⟨resolved.1,fresh,resolved.2.2⟩,valid⟩

/-- Source slots are indexed after the library globals. The caller
frame stages the three corresponding formals at temporaries 6–8.
Only the scalar and current count appear in the integer environment. -/
def slot (base i : Nat) (k : IntKind) : expr :=
  .Etempvar (tempId (6 + (i - base))) (intType k)

def operands (key : Procedure.Argument gs) : List expr :=
  [.Etempvar (tempId 6) voidPtr,lowerIntegerWith (slot gs.length) key.term.tree,
    .Etempvar (tempId 8) (intType .u64)]

theorem arguments (key : Procedure.Argument gs) (len : InRange .u64 n) (arg : InRange .s32 c)
    (root : PTree.get (tempId 6) le = some (ptrValue byte (ids ref.id) start))
    (needle : PTree.get (tempId 7) le = some (intValue .s32 c))
    (count : PTree.get (tempId 8) le = some (intValue .u64 n)) :
    ExactArgs ge e le m (operands key) [voidPtr,intType .s32,intType .u64]
      [ptrValue byte (ids ref.id) start,intValue .s32 (key.value n c),intValue .u64 n] := by
  have typed (i k) : typeof (slot gs.length i k) = intType k := rfl
  have matching (i k x) (eq : Procedure.Argument.inputs gs n c i = some (k,x)) :
      ExactValue ge e le m (slot gs.length i k) (intValue k x) := by
    unfold Procedure.Argument.inputs at eq
    split at eq
    · rename_i pos
      subst i
      cases eq
      rw [slot,Nat.add_sub_cancel_left]
      exact temp_exact _ needle
    · split at eq
      · rename_i pos
        subst i
        cases eq
        rw [slot,Nat.add_sub_cancel_left]
        exact temp_exact _ count
      · contradiction
  have ev := key.evaluates n c len arg
  refine .cons (temp_exact _ root) rfl (.cons (integer_exact_with ev typed matching) ?_
    (.cons (temp_exact _ count) rfl .nil))
  rw [lowerIntegerWith_type typed,IntegerTerm.tree_kind]
  exact (Binding.mk (tempId 7) (.integer (.fixed .s32)) _ ev.range).self_cast m

def invoke (route : Procedure.Route) (i : Nat) (key : Procedure.Argument gs) :=
  callCode (some (destination route)) (Static.poolId 0 i) [voidPtr,intType .s32,intType .u64] (resultType route)
    (operands key)

def body (p : Procedure.Pair route) :=
  statement.Ssequence (invoke route p.first.toNat p.before) (invoke .count p.second.toNat p.after)

def definition (p : Procedure.Pair route) : function :=
  ProcedureFrame.definition (max p.first.toNat p.second.toNat) (body p)

theorem signature (p : Procedure.Pair route) :
    type_of_fundef (.Internal (definition p)) = RecordClient.prototype := rfl

private theorem use {N : Nat} (key : Procedure.Argument gs) (link : Links ge e i a) (bound : n ≤ N)
    (ok : ValidContents h w) (s : Slice w ref start xs) (arg : InRange .s32 c)
    (live : Realizes h ids m) (known : Agrees h w ids m)
    (root : PTree.get (tempId 6) le = some (ptrValue byte (ids ref.id) start))
    (needle : PTree.get (tempId 7) le = some (intValue .s32 c))
    (count : PTree.get (tempId 8) le = some (intValue .u64 n)) :
    Executes standard (callCost a) N xi ge fn k e le m (invoke route i key)
      fun tr out after => tr = E0 ∧ Realizes h ids after ∧
        Mem.unchanged_on (Transfer.outside m (ids ref.id) start n) m after ∧
        ∃ y len, Agrees h y ids after ∧ post a ref start xs (key.value n c) w y len ∧
          PTree.get (tempId 6) out = some (ptrValue byte (ids ref.id) start) ∧
          PTree.get (tempId 7) out = some (intValue .s32 c) ∧
          PTree.get (tempId 8) out = some (intValue .u64 len) := by
  obtain ⟨f,resolved,valid⟩ := link.witness
  have called : Returns standard (costs a.time a.peak CResource.zero) N xi ge (.Internal f)
      [ptrValue byte (ids ref.id) start,intValue .s32 (key.value n c),intValue .u64 n] m
      (ProcedureFrame.Result ref start n ids m (post a ref start xs (key.value n c) w)
        (binds route (ptrValue byte (ids ref.id) start) n)) := by
    intro k hk
    apply Total.weaken (valid ok s (key.evaluates n c s.length arg).range live known xi k hk)
    rintro _ _ ⟨done,cap⟩
    exact ⟨done,standard_iff.mpr ((standard_iff.mp cap).relax
      (a.time_mono bound) (a.peak_mono bound) (Nat.le_refl _))⟩
  apply Executes.call (standard_tick _) resolved (arguments key s.length arg root needle count) called
  rintro _ v _ ⟨rfl,world,kept,y,len,agree,done,ret⟩
  refine ⟨rfl,world,kept,y,len,agree,done,?_⟩
  cases route with
  | count =>
    change v = intValue .u64 len at ret
    subst v
    exact ⟨(PTree.gso _ _ (by decide : tempId 6 ≠ tempId 8)).trans root,
      (PTree.gso _ _ (by decide : tempId 7 ≠ tempId 8)).trans needle,PTree.gss _ _ _⟩
  | address =>
    change v = ptrValue byte (ids ref.id) start ∧ len = n at ret
    obtain ⟨rfl,rfl⟩ := ret
    exact ⟨PTree.gss _ _ _,(PTree.gso _ _ (by decide : tempId 7 ≠ tempId 6)).trans needle,
      (PTree.gso _ _ (by decide : tempId 8 ≠ tempId 6)).trans count⟩

/-- The second call writes only inside a prefix of the first call's
permitted slice, including when that prefix is empty. -/
private theorem frame {mid after : mem} {len : Nat} (bound : len ≤ n)
    (first : Mem.unchanged_on (Transfer.outside m (ids ref.id) start n) m mid)
    (second : Mem.unchanged_on (Transfer.outside mid (ids ref.id) start len) mid after) :
    Mem.unchanged_on (Transfer.outside m (ids ref.id) start n) m after := by
  refine Mem.unchanged_on_trans _ _ mid _ first ?_
  apply Mem.unchanged_on_implies _ _ _ _ second
  rintro q j ⟨valid,apart⟩ _
  refine ⟨Mem.valid_block_unchanged_on _ _ _ _ first valid,?_⟩
  rcases apart with ne | lo | hi
  · exact .inl ne
  · exact .inr (.inl lo)
  · exact .inr (.inr (by omega))

/-- Each scalar term reads the saved scalar and the count in effect at
its call. The second count, heap and source contents come from the first
execution. The composed behavior retains both ordered source logs. -/
theorem execute (p : Procedure.Pair route) (left : Links ge e p.first.toNat a)
    (right : Links ge e p.second.toNat b)
    (ok : ValidContents h w) (s : Slice w ref start xs) (arg : InRange .s32 c)
    (live : Realizes h ids m) (known : Agrees h w ids m)
    (root : PTree.get (tempId 6) le = some (ptrValue byte (ids ref.id) start))
    (needle : PTree.get (tempId 7) le = some (intValue .s32 c))
    (count : PTree.get (tempId 8) le = some (intValue .u64 n)) :
    Executes standard (bodyCost a b) n xi ge fn k e le m (body p)
      (ProcedureFrame.Effect ref start n ids m (post (a.seq b p) ref start xs c w)) := by
  apply Executes.seq (standard_tick n)
    (use p.before left (Nat.le_refl _) ok s arg live known root needle count)
  rintro _ _ mid ⟨rfl,world,kept,y,len,agree,⟨l,first⟩,ptr,saved,current⟩
  have safe := a.op.safe first
  obtain ⟨ys,slice⟩ := safe.prefix
  have next := use (fn := fn) (k := k) (xi := xi) p.after right safe.le safe.valid slice arg world agree
    ptr saved current
  apply Total.weaken next
  rintro _ _ ⟨⟨_,after,rfl,silent,final,outside,z,r,seen,⟨log,second⟩,_,_,result⟩,cap⟩
  refine ⟨⟨_,after,rfl,silent,final,frame safe.le kept outside,z,r,seen,?_,result⟩,cap⟩
  exact ⟨l ++ log,len,ys,y,l,log,⟨arg,first⟩,slice,⟨arg,second⟩,rfl⟩

/-- Independent of both provider implementations and of the rest of the
linked image. In particular the slots may be equal. -/
theorem lowering (p : Procedure.Pair route) (left : Links ge empty_env p.first.toNat a)
    (right : Links ge empty_env p.second.toNat b) :
    Consumes ge (definition p) (a.seq b p) := by
  intro h dn c start n ref w xs ids m ok s arg world agree xi
  apply ProcedureFrame.run (offset := max p.first.toNat p.second.toNat) (body := body p)
    (time := (bodyCost a b).get .head) (peak := ((bodyCost a b).get (.tail .head)).peak)
    s arg world agree
  intro e fn k le mid visible live known root needle count
  exact execute p (left.visible (visible _ (Nat.le_max_left _ _)))
    (right.visible (visible _ (Nat.le_max_right _ _))) ok s arg live known root needle count

end LeanC.Native.ProcedureSequence
