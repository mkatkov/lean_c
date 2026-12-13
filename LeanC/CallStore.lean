import LeanC.IntegerPair
import LeanC.ScalarStore
import LeanC.OperationSequence

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {sz : CIntSize} {sg : Bool} {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {tree : Control a} {bindings : I → IntegerBindings} {k r dst : IntKind}
    {x y : I → Int} {callee : IntegerCall.Callee scope k r} {body : IntegerCall.Body k r x y}

namespace IntegerCall

/-- This conversion belongs to the assignment. Its work is charged even
when Clight implements it as part of the store instruction. -/
def converted (dst : IntKind) (callee : IntegerCall.Callee scope k r)
    (a : CExpr (ScopedDraft scope) (CIntType sz sg)) (body : Body k r x y) :
    CExpr (ScopedDraft scope) (CIntType dst.size dst.signed) :=
  .cast (invoke callee a body) (.integer dst.size dst.signed)

theorem convertedFixed (tree : Control a) (dst : IntKind) (callee : IntegerCall.Callee scope k r)
    (body : Body k r x y) (n : Nat) :
    exprTimeFn (converted dst callee a body) n = exprTimeFn (converted dst callee a body) 0 ∧
    exprMemFn (converted dst callee a body) n = exprMemFn (converted dst callee a body) 0 := by
  change exprTimeFn (invoke callee a body) n + 1 = exprTimeFn (invoke callee a body) 0 + 1 ∧
    exprMemFn (invoke callee a body) n = exprMemFn (invoke callee a body) 0
  rw [(charges tree callee body n 0).1,(charges tree callee body 0 0).1,(tree.constant n).1,
    (charges tree callee body n 0).2,(charges tree callee body 0 0).2]
  exact ⟨rfl,rfl⟩

end IntegerCall

open IntegerCall

namespace Aggregate.FieldAccess
variable {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef (ScopedDraft scope) S} {source : CExpr (ScopedDraft scope) α}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {field : FieldAccess base source path u' tag v ds (.plainRead (.scalarInt dst))}

structure PreparedCallStore (ctx : ScopedDraft scope)
    (_field : FieldAccess base source path u' tag v ds (.plainRead (.scalarInt dst)))
    (tree : Control a) (bindings : I → IntegerBindings) (x : I → Int)
    (callee : IntegerCall.Callee scope k r) (body : Body k r x y) : Prop where
  call : Prepared ctx tree bindings x callee body
  resources : CExpr.ResourceProof ctx source (storeRhs (converted dst callee a body))

theorem prepareCallStore (field : FieldAccess base source path u' tag v ds (.plainRead (.scalarInt dst)))
    (call : Prepared ctx tree bindings x callee body)
    (resources : CExpr.ResourceProof ctx source (storeRhs (converted dst callee a body)) :=
      by exact sourceResources) :
    field.PreparedCallStore ctx tree bindings x callee body := ⟨call,resources⟩

theorem prepareCallStoreConstant
    (field : FieldAccess base source path u' tag v ds (.plainRead (.scalarInt dst)))
    (call : Prepared (CExpr.constantLimits scope) tree bindings x callee body) :
    field.PreparedCallStore (CExpr.constantLimits scope) tree bindings x callee body :=
  ⟨call,CExpr.fixedAssignment (fun n =>
    ⟨(field.constant n).1,(field.constant n).2.trans (field.constant 0).2.symm⟩)
    (convertedFixed tree dst callee body)⟩

theorem PreparedCallStore.reload (h : field.PreparedCallStore ctx tree bindings x callee body)
    (resources : CExpr.ResourceProof ctx source := by exact sourceResources) :
    field.PreparedRead ctx (fun i => convertInt dst (y i)) (fun i => convertInt dst (y i)) :=
  ⟨h.call.arg.domain,fun i => field.plain_observe (convert_range dst (y i)),resources⟩

end Aggregate.FieldAccess

namespace Heap.Pointer
variable {dest : CExpr (ScopedDraft scope) (CPointerType (ScalarDecl.integer (.fixed dst)).type)}
    {path : Pointer (.integer (.fixed dst)) dest}
    {heap : I → CHeap scalarTarget} {len : I → Int}
    {out : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer (.fixed dst),len i⟩} {first : I → Nat}
    {element : ∀ i, Fin (len i).toNat} {contents : I → Contents}

structure PreparedCallStore (ctx : ScopedDraft scope) (path : Pointer (.integer (.fixed dst)) dest)
    {heap : I → CHeap scalarTarget} {len : I → Int}
    (out : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer (.fixed dst),len i⟩)
    (first : I → Nat) (element : ∀ i, Fin (len i).toNat) (contents : I → Contents)
    (tree : Control a) (bindings : I → IntegerBindings) (x : I → Int)
    (callee : IntegerCall.Callee scope k r) (body : Body k r x y) : Prop where
  call : IntegerCall.Prepared ctx tree bindings x callee body
  store : StoreContract ctx path out first element contents bindings (converted dst callee a body)

theorem prepareCallStore (call : IntegerCall.Prepared ctx tree bindings x callee body)
    (defined : Defined path bindings out first (fun i => (element i).val))
    (valid : ∀ i, ValidContents (heap i) (contents i))
    (resources : CExpr.ResourceProof ctx (.deref dest) (storeRhs (converted dst callee a body)) :=
      by exact sourceResources) :
    PreparedCallStore ctx path out first element contents tree bindings x callee body :=
  ⟨call,defined,valid,resources⟩

theorem prepareCallStoreConstant
    (call : IntegerCall.Prepared (CExpr.constantLimits scope) tree bindings x callee body)
    (defined : Defined path bindings out first (fun i => (element i).val))
    (valid : ∀ i, ValidContents (heap i) (contents i)) :
    PreparedCallStore (CExpr.constantLimits scope) path out first element contents tree bindings x callee body :=
  ⟨call,defined,valid,CExpr.fixedAssignment (fun n =>
    ⟨congrArg Nat.succ (path.constant n).1,
      (path.constant n).2.trans (path.constant 0).2.symm⟩)
    (convertedFixed tree dst callee body)⟩

namespace PreparedCallStore
variable (h : PreparedCallStore ctx path out first element contents tree bindings x callee body)

def updated (h : PreparedCallStore ctx path out first element contents tree bindings x callee body)
    (i : I) : Input (.integer (.fixed dst)) :=
  ⟨heap i,len i,out i,write (contents i) (out i) (element i) (convertInt dst (y i)),
    (element i).val,convertInt dst (y i),(h.store.written i (convert_range dst (y i))).2,
    convert_range dst _⟩

theorem reload (resources : CExpr.ResourceProof ctx (.deref dest) := by exact sourceResources) :
    PreparedRead ctx path bindings first h.updated := by
  refine ⟨⟨h.store.defined.domain,h.store.defined.separate,?_⟩,
    fun i => (h.store.written i (convert_range dst (y i))).1,resources⟩
  intro i
  simp only [updated,Int.toNat_natCast]
  exact h.store.defined.run i

variable {p q : IntKind} {z result : I → Int} {ref : Callee scope p q}
    {addr : CExpr (ScopedDraft scope) (CPointerType (ScalarDecl.integer (.fixed dst)).type)}
    {next : Pointer (.integer (.fixed dst)) addr} {otherLen : I → Int}
    {other : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer (.fixed dst),otherLen i⟩}
    {origin : I → Nat} {cell : ∀ i, Fin (otherLen i).toNat} {fn : Body p q z result}

/-- The second call reads through its own pointer in the heap left by
the first store. Both paths use the same typed input context. -/
structure ThenReadAt
    (h : PreparedCallStore ctx path out first element contents tree bindings x callee body)
    (next : Pointer (.integer (.fixed dst)) addr)
    (other : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer (.fixed dst),otherLen i⟩)
    (origin : I → Nat) (cell : ∀ i, Fin (otherLen i).toNat)
    (ref : Callee scope p q) (fn : Body p q z result) : Prop where
  defined : Defined next bindings other origin (fun i => (cell i).val)
  roots : ∀ i, path.RootsAgree bindings out first next other origin i
  known : ∀ i, (h.updated i).contents (other i).id (cell i).val = some (z i)
  readCost : CExpr.ResourceProof ctx (.deref addr)
  linked : Compatible callee body ref fn
  accounted : (contract fn).Accounted ctx ref.toNat
  resources : CExpr.SequenceProof ctx (.deref dest) (storeRhs (converted dst callee a body))
    (invoke ref (.deref addr) fn) none

theorem thenReadAt
    (h : PreparedCallStore ctx path out first element contents tree bindings x callee body)
    (next : Pointer (.integer (.fixed dst)) addr)
    (other : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer (.fixed dst),otherLen i⟩)
    (origin : I → Nat) (cell : ∀ i, Fin (otherLen i).toNat)
    (ref : Callee scope p q) (fn : Body p q z result)
    (defined : Defined next bindings other origin (fun i => (cell i).val))
    (roots : ∀ i, path.RootsAgree bindings out first next other origin i :=
      by exact sameOrigin _ _ _ _ _)
    (known : ∀ i, (h.updated i).contents (other i).id (cell i).val = some (z i) :=
      by intro _; exact ite_eq_left ⟨rfl,rfl⟩)
    (linked : Compatible callee body ref fn := by first | exact .inr ⟨rfl,rfl,rfl,rfl⟩ | exact .inl (by decide))
    (read : CExpr.ResourceProof ctx (.deref addr) := by exact sourceResources)
    (accounted : (contract fn).Accounted ctx ref.toNat := by exact sourceCosts)
    (resources : CExpr.SequenceProof ctx (.deref dest) (storeRhs (converted dst callee a body))
      (invoke ref (.deref addr) fn) none := by exact ⟨sourceResources,sourceResources,sourceCosts,sourceCosts⟩) :
    h.ThenReadAt next other origin cell ref fn :=
  ⟨defined,roots,known,read,linked,accounted,resources⟩

theorem thenReadAtConstant
    (h : PreparedCallStore (CExpr.constantLimits scope) path out first element contents tree bindings x callee body)
    (next : Pointer (.integer (.fixed dst)) addr)
    (other : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer (.fixed dst),otherLen i⟩)
    (origin : I → Nat) (cell : ∀ i, Fin (otherLen i).toNat)
    (ref : Callee scope p q) (fn : Body p q z result)
    (defined : Defined next bindings other origin (fun i => (cell i).val))
    (roots : ∀ i, path.RootsAgree bindings out first next other origin i :=
      by exact sameOrigin _ _ _ _ _)
    (known : ∀ i, (h.updated i).contents (other i).id (cell i).val = some (z i) :=
      by intro _; exact ite_eq_left ⟨rfl,rfl⟩)
    (linked : Compatible callee body ref fn := by first | exact .inr ⟨rfl,rfl,rfl,rfl⟩ | exact .inl (by decide)) :
    h.ThenReadAt next other origin cell ref fn := by
  have fixed : ∀ n, exprTimeFn (.deref addr) n = exprTimeFn (.deref addr) 0 ∧
      exprMemFn (.deref addr) n = 0 :=
    fun n => ⟨congrArg Nat.succ (next.constant n).1,(next.constant n).2⟩
  exact h.thenReadAt next other origin cell ref fn defined roots known linked
    (CExpr.constantResources fixed) trivial (h.store.resources.seqConstant (fixedInvocation ref fn fixed))

/-- Reading through the original path needs no further pointer or value proof. -/
abbrev ThenReadCall
    (h : PreparedCallStore ctx path out first element contents tree bindings x callee body)
    (ref : Callee scope p q) (fn : Body p q (fun i => convertInt dst (y i)) result) :=
  h.ThenReadAt path out first element ref fn

theorem thenReadCall
    (h : PreparedCallStore ctx path out first element contents tree bindings x callee body)
    (ref : Callee scope p q) (fn : Body p q (fun i => convertInt dst (y i)) result)
    (linked : Compatible callee body ref fn := by first | exact .inr ⟨rfl,rfl,rfl,rfl⟩ | exact .inl (by decide))
    (read : CExpr.ResourceProof ctx (.deref dest) := by exact sourceResources)
    (accounted : (contract fn).Accounted ctx ref.toNat := by exact sourceCosts)
    (resources : CExpr.SequenceProof ctx (.deref dest) (storeRhs (converted dst callee a body))
      (invoke ref (.deref dest) fn) none := by exact ⟨sourceResources,sourceResources,sourceCosts,sourceCosts⟩) :
    h.ThenReadCall ref fn :=
  h.thenReadAt path out first element ref fn h.store.defined
    (linked := linked) (read := read) (accounted := accounted) (resources := resources)

theorem thenReadCallConstant
    (h : PreparedCallStore (CExpr.constantLimits scope) path out first element contents tree bindings x callee body)
    (ref : Callee scope p q) (fn : Body p q (fun i => convertInt dst (y i)) result)
    (linked : Compatible callee body ref fn := by first | exact .inr ⟨rfl,rfl,rfl,rfl⟩ | exact .inl (by decide)) :
    h.ThenReadCall ref fn :=
  h.thenReadAtConstant path out first element ref fn h.store.defined (linked := linked)

namespace ThenReadAt
variable {h : PreparedCallStore ctx path out first element contents tree bindings x callee body}
    (use : h.ThenReadAt next other origin cell ref fn)

include use in
/-- Aliases see the converted value. Every disjoint read needs a
previously known value, even if its numeric index is the same. -/
theorem observed (i : I) :
    if (other i).id = (out i).id ∧ (cell i).val = (element i).val
    then z i = convertInt dst (y i)
    else contents i (other i).id (cell i).val = some (z i) := by
  have known := use.known i
  simp only [updated,Heap.write] at known
  split
  · rename_i eq
    exact (Option.some.inj ((ite_eq_left eq).symm.trans known)).symm
  · rename_i ne
    exact (ite_eq_right ne).symm.trans known

def input (use : h.ThenReadAt next other origin cell ref fn) (i : I) : Input (.integer (.fixed dst)) :=
  ⟨heap i,otherLen i,other i,(h.updated i).contents,(cell i).val,z i,
    Heap.read_some.mpr ⟨cell i,rfl,use.known i⟩,
    (h.store.written i (convert_range dst (y i))).1 (other i) (cell i) (use.known i)⟩

theorem read : PreparedRead ctx next bindings origin use.input := by
  refine ⟨⟨use.defined.domain,use.defined.separate,?_⟩,
    fun i => (h.store.written i (convert_range dst (y i))).1,use.readCost⟩
  intro i
  simp only [input,Int.toNat_natCast]
  exact use.defined.run i

include use in
theorem bodyReady : fn.scalar.Prepared (CExpr.constantLimits (parameterTypes [p])).forReturn := by
  letI := use.defined.domain
  exact prepareScalarConstant fn.scalar

end ThenReadAt
end PreparedCallStore
end Heap.Pointer

theorem Control.no_calls {Γ : Type u} [CContext Γ] {sz sg} {a : CExpr Γ (CIntType sz sg)}
    (tree : Control a) : exprCalls a = [] := by
  induction tree with
  | leaf h =>
    obtain ⟨t,rfl⟩ := h
    induction t <;> simp_all only [I32.toExpr,exprCalls,List.append_nil]
  | integer t | scalar t => exact t.no_calls
  | cast _ _ ih => exact ih
  | tern _ _ _ _ g y n => simp only [exprCalls,g,y,n,List.append_nil]
  | land _ _ l r | lor _ _ l r => simp only [exprCalls,l,r,List.append_nil]

theorem Heap.Pointer.no_calls {Γ : Type u} [CContext Γ] {d : ScalarDecl}
    {a : CExpr Γ (CPointerType d.type)} (path : Heap.Pointer d a) : exprCalls a = [] := by
  induction path with
  | var => rfl
  | add _ delta ih => simp only [exprCalls,ih,delta.no_calls,List.append_nil]
  | tern test _ _ left right => simp only [exprCalls,test.no_calls,left,right,List.append_nil]

namespace Heap.WriteThrough
open Aggregate

/-- The body uses ordinary positional references in its own scope.
The same dereference occurs on both sides of the memory transition. -/
abbrev slots (d : ScalarDecl) := [CPointerType d.type,d.type]
abbrev params (d : ScalarDecl) := CVarScope.cons (CPointerType d.type) (.cons d.type .nil)
abbrev FunctionRef (scope : List Type) (d : ScalarDecl) :=
  CVarRef (ScopedDraft scope) (CFunctionType (params d) false d.type)

def location (d : ScalarDecl) : CExpr (ScopedDraft (slots d)) d.type :=
  .deref (.var ⟨0,rfl⟩)

def value (d : ScalarDecl) : CExpr (ScopedDraft (slots d)) d.type := .var ⟨1,rfl⟩

theorem operations (d : ScalarDecl) :
    CExpr.SequenceProof (CExpr.constantLimits (slots d))
      (location d) (storeRhs (value d)) (location d) none :=
  (CExpr.fixedAssignment (fun _ => ⟨rfl,rfl⟩) (fun _ => ⟨rfl,rfl⟩)).seqConstant
    (CExpr.fixedResources fun _ => ⟨rfl,rfl⟩)

def time (d : ScalarDecl) := (returnTime (operations d).time).val
def cells (d : ScalarDecl) (n : Nat) := (operations d).cells.val n + (slots d).length
def charges (d : ScalarDecl) : SourceCosts := SourceCosts.activation (operations d).charges (slots d).length

/-- The contract of the call is justified by the assignment and the
second read. Parameter cells stay live through both operations. -/
theorem activation (d : ScalarDecl) (n : Nat) :
    CExpr.Usage.Fits (fun t m => ∃ a b,
      (((location d).assignment (value d) n).seq ((location d).usage n)) a b ∧
      t = a + 1 ∧ m = b + (slots d).length) (time d n) (cells d n) := by
  obtain ⟨⟨a,b,run⟩,fits⟩ := (operations d).bounds n
  refine ⟨⟨_,_,a,b,run,rfl,rfl⟩,?_⟩
  rintro _ _ ⟨_,_,used,rfl,rfl⟩
  exact ⟨Nat.add_le_add_right (fits used).1 _,Nat.add_le_add_right (fits used).2 _⟩

variable {d : ScalarDecl}
    {p : CVarRef (ScopedDraft scope) (CPointerType d.type)}
    {v : CVarRef (ScopedDraft scope) d.type} {fn : FunctionRef scope d}
    {heap : I → CHeap scalarTarget} {len : I → Int}
    {out : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩}
    {cell : ∀ i, Fin (len i).toNat} {contents : I → Contents} {z : I → Int}

/-- The original typed arguments of one writer call. A computed pair
shares the integer environment used for pointer selection and for the
scalar proof. Both cases feed the same two positions in the prototype. -/
inductive Actuals (scope : List Type) (d : ScalarDecl) (I : Type u) where
  | locals (p : CVarRef (ScopedDraft scope) (CPointerType d.type))
      (v : CVarRef (ScopedDraft scope) d.type)
  | computed {ptr : CExpr (ScopedDraft scope) (CPointerType d.type)}
      {env : I → IntegerBindings} {value : I → d.Value}
      (path : Pointer d ptr) (first : I → Nat)
      (rhs : CheckedScalarExpr (ScopedDraft scope) env d value .x86_64)

namespace Actuals
variable (args : Actuals scope d I)

def address : Actuals scope d I → CExpr (ScopedDraft scope) (CPointerType d.type)
  | .locals p _ => .var p
  | .computed (ptr := ptr) .. => ptr

def path : (args : Actuals scope d I) → Pointer d args.address
  | .locals p _ => .var p
  | .computed a _ _ => a

def scalar : Actuals scope d I → CExpr (ScopedDraft scope) d.type
  | .locals _ v => .var v
  | .computed _ _ rhs => rhs.term.expr

def env : Actuals scope d I → I → IntegerBindings
  | .locals .. => fun _ _ => none
  | .computed (env := env) .. => env

def start (args : Actuals scope d I) (cell : ∀ i, Fin (len i).toNat) (i : I) :=
  match args with
  | .locals .. => (cell i).val
  | .computed _ first _ => first i

def Valid (args : Actuals scope d I)
    (out : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩) (cell : ∀ i, Fin (len i).toNat) (z : I → Int) :=
  match args with
  | .locals p v => p.toNat ≠ v.toNat
  | .computed (value := val) (env := env) path first _ =>
    path.Defined env out first (fun i => (cell i).val) ∧ ∀ i, z i = d.stored (val i)

def terms (i : Fin (slots d).length) :
    @CExpr (ScopedDraft scope) _ ((slots d).get i) ((params d).witnessAt i) :=
  match i with
  | ⟨0,_⟩ => args.address
  | ⟨1,_⟩ => args.scalar

def invoke (fn : FunctionRef scope d) : CExpr (ScopedDraft scope) d.type :=
  .invoke fn args.terms (time d) (cells d)

def work := exprTimeFn args.address 0 + exprTimeFn args.scalar 0 + 7 + 1
def readWork := exprTimeFn args.address 0 + 1

theorem costs (fn : FunctionRef scope d) (n : Nat) :
    exprTimeFn (args.invoke fn) n = args.work ∧ exprMemFn (args.invoke fn) n = 2 := by
  have sc : args.scalar.scalarCost := by
    cases args with
    | locals => exact CExpr.ScalarCost.leaf 1
    | computed _ _ rhs => exact rhs.term.scalarCost
  change exprTimeFn args.address n + (exprTimeFn args.scalar n + 0) + 7 + 1 = _ ∧
    max (exprMemFn args.address n) (max (exprMemFn args.scalar n) 2) = 2
  rw [(args.path.constant n).1,(args.path.constant n).2,(sc n).1,(sc n).2.1]
  exact ⟨rfl,rfl⟩

theorem read_costs (n : Nat) :
    exprTimeFn (.deref args.address) n = args.readWork ∧ exprMemFn (.deref args.address) n = 0 :=
  ⟨congrArg Nat.succ (args.path.constant n).1,(args.path.constant n).2⟩

theorem usage_of_path (fn : FunctionRef scope d) (i : I) (n w : Nat)
    (path : args.path.pathCost (args.env i) n w 0) :
    let write := w + exprTimeFn args.scalar 0 + 7 + 1
    (args.invoke fn).usage n write 2 := by
  intro write
  have addr := args.path.pathCost_subset _ _ path
  have scalar : args.scalar.usage n (exprTimeFn args.scalar 0) 0 := by
    cases args with
    | locals => exact ⟨rfl,rfl⟩
    | computed _ _ rhs => exact ((rhs.term.scalarCost n).2.2 _ _).mpr ⟨rfl,rfl⟩
  have activationPath :
      (((location d).assignment (value d) n).seq ((location d).usage n)) 6 0 := by
    change ((CExpr.Usage.unit.seq .unit).seq (CExpr.Usage.unit.seq .unit)).seq (CExpr.Usage.unit.seq .unit) 6 0
    simp only [CExpr.Usage.unit,CExpr.Usage.seq_exact]
    exact ⟨rfl,rfl⟩
  have cost := (activation d n).2 (t := 7) (m := 2) ⟨6,0,activationPath,rfl,rfl⟩
  change ((args.address.usage n).seq ((args.scalar.usage n).seq
    (.call (time d n) (cells d n)))) write 2
  exact ⟨w,0,exprTimeFn args.scalar 0 + 8,2,addr,⟨_,_,8,2,scalar,
    ⟨7,2,1,0,cost,⟨rfl,rfl⟩,rfl,rfl⟩,rfl,rfl⟩,by unfold write; omega,rfl⟩

end Actuals

def terms (p : CVarRef (ScopedDraft scope) (CPointerType d.type))
    (v : CVarRef (ScopedDraft scope) d.type) :=
  (Actuals.locals (I := Unit) p v).terms

def call (fn : FunctionRef scope d) (p : CVarRef (ScopedDraft scope) (CPointerType d.type))
    (v : CVarRef (ScopedDraft scope) d.type) : CExpr (ScopedDraft scope) d.type :=
  (Actuals.locals (I := Unit) p v).invoke fn

theorem bounds (fn : FunctionRef scope d) (p : CVarRef (ScopedDraft scope) (CPointerType d.type))
    (v : CVarRef (ScopedDraft scope) d.type) (n : Nat) :
    time d n = 7 ∧ cells d n = 2 ∧
    exprTimeFn (call fn p v) n = 10 ∧ exprMemFn (call fn p v) n = 2 := ⟨rfl,rfl,rfl,rfl⟩

def site (fn : FunctionRef scope d) : CallSite :=
  ⟨fn.toNat,CFunctionType (params d) false d.type,time d,cells d⟩

theorem Actuals.call_sites (args : Actuals scope d I) (fn : FunctionRef scope d) :
    exprCalls (args.invoke fn) = [site fn] := by
  have sc : exprCalls args.scalar = [] := by
    cases args with
    | locals => rfl
    | computed _ _ rhs => exact rhs.term.no_calls
  change site fn :: (exprCalls args.address ++ (exprCalls args.scalar ++ [])) = _
  rw [args.path.no_calls,sc]
  rfl

/-- Install the derived body price at this slot for any additional source
resource. Its two operations contain no nested calls. -/
def prices {R : Type} [CResourceType R] [CResource R] (fn : FunctionRef scope d)
    (base : SourceCharges R) : SourceCharges R :=
  {base with invoke := fun slots call =>
    if call.slot = fn.toNat then charges d base else base.invoke slots call}

theorem priced {R : Type} [CResourceType R] [CResource R] (fn : FunctionRef scope d)
    (base : SourceCharges R) :
    charges d (prices fn base) = (prices fn base).invoke scope (site fn) := by
  change charges d base = if fn.toNat = fn.toNat then charges d base else base.invoke scope (site fn)
  exact (ite_eq_left rfl).symm

/-- The input selects an existing writable cell. No value is required
there until the assignment. The source resource model must cover the
actual body at the selected function slot. -/
structure Prepared (ctx : ScopedDraft scope) (fn : FunctionRef scope d)
    (args : Actuals scope d I)
    {heap : I → CHeap scalarTarget} {len : I → Int}
    (out : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩) (cell : ∀ i, Fin (len i).toNat)
    (contents : I → Contents) (z : I → Int) : Prop where
  domain : Nonempty I
  actuals : args.Valid out cell z
  valid : ∀ i, ValidContents (heap i) (contents i)
  range : ∀ i, scalarRange d.kind (z i)
  resources : CExpr.ResourceProof ctx (args.invoke fn)
  accounted : ctx.coversCall scope (site fn) (charges d)

theorem prepare [Nonempty I] (ctx : ScopedDraft scope) (fn : FunctionRef scope d)
    (p : CVarRef (ScopedDraft scope) (CPointerType d.type)) (v : CVarRef (ScopedDraft scope) d.type)
    (out : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩) (cell : ∀ i, Fin (len i).toNat)
    (valid : ∀ i, ValidContents (heap i) (contents i))
    (range : ∀ i, scalarRange d.kind (z i)) (apart : p.toNat ≠ v.toNat := by decide)
    (resources : CExpr.ResourceProof ctx (call fn p v) := by exact sourceResources)
    (accounted : ctx.coversCall scope (site fn) (charges d) := by exact sourceCosts) :
    Prepared ctx fn (.locals p v) out cell contents z :=
  ⟨inferInstance,apart,valid,range,resources,accounted⟩

theorem prepareConstant [Nonempty I] (fn : FunctionRef scope d)
    (p : CVarRef (ScopedDraft scope) (CPointerType d.type)) (v : CVarRef (ScopedDraft scope) d.type)
    (out : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩) (cell : ∀ i, Fin (len i).toNat)
    (valid : ∀ i, ValidContents (heap i) (contents i))
    (range : ∀ i, scalarRange d.kind (z i)) (apart : p.toNat ≠ v.toNat := by decide) :
    Prepared (CExpr.constantLimits scope) fn (.locals p v) out cell contents z :=
  ⟨inferInstance,apart,valid,range,CExpr.fixedResources (fun _ => ⟨rfl,rfl⟩),trivial⟩

variable {args : Actuals scope d I}

theorem Prepared.apart (h : Prepared ctx fn (.locals p v) out cell contents z) :
    p.toNat ≠ v.toNat := h.actuals

theorem Prepared.defined (h : Prepared ctx fn args out cell contents z) :
    args.path.Defined args.env out (args.start cell) (fun i => (cell i).val) := by
  cases args with
  | locals =>
    exact ⟨h.domain,fun _ => rfl,fun i => ⟨0,.var (Nat.le_of_lt (cell i).isLt)⟩⟩
  | computed => exact h.actuals.1

variable {ptr : CExpr (ScopedDraft scope) (CPointerType d.type)} {path : Pointer d ptr}
    {env : I → IntegerBindings} {val : I → d.Value} {first : I → Nat}

/-- The actual value is forced by the scalar evaluation. The destination
must be writable at the selected position, including on a first store. -/
theorem compute (ctx : ScopedDraft scope) (fn : FunctionRef scope d)
    (defined : path.Defined env out first (fun i => (cell i).val))
    (valid : ∀ i, ValidContents (heap i) (contents i))
    (rhs : CheckedScalarExpr (ScopedDraft scope) env d val .x86_64)
    (resources : CExpr.ResourceProof ctx ((Actuals.computed path first rhs).invoke fn) :=
      by exact sourceResources)
    (accounted : ctx.coversCall scope (site fn) (charges d) := by exact sourceCosts) :
    Prepared ctx fn (.computed path first rhs) out cell contents (fun i => d.stored (val i)) :=
  ⟨defined.domain,⟨defined,fun _ => rfl⟩,valid,fun _ => d.stored_range _,resources,accounted⟩

theorem computeConstant (fn : FunctionRef scope d)
    (defined : path.Defined env out first (fun i => (cell i).val))
    (valid : ∀ i, ValidContents (heap i) (contents i))
    (rhs : CheckedScalarExpr (ScopedDraft scope) env d val .x86_64) :
    Prepared (CExpr.constantLimits scope) fn (.computed path first rhs) out cell contents
      (fun i => d.stored (val i)) := by
  have fixed := (Actuals.computed path first rhs).costs fn
  exact compute _ fn defined valid rhs (CExpr.fixedResources fun n =>
    ⟨(fixed n).1.trans (fixed 0).1.symm,(fixed n).2.trans (fixed 0).2.symm⟩) trivial

def Prepared.updated (h : Prepared ctx fn args out cell contents z) (i : I) : Input d :=
  ⟨heap i,len i,out i,write (contents i) (out i) (cell i) (z i),(cell i).val,z i,
    read_write _ _ _ _,h.range i⟩

theorem Prepared.validAfter (h : Prepared ctx fn args out cell contents z) (i : I) :
    ValidContents (heap i) (h.updated i).contents :=
  ValidContents.write (h.valid i) (out i) (cell i) (h.range i)


abbrev Consumer (scope : List Type) (d result : ScalarDecl) :=
  CVarRef (ScopedDraft scope) (CFunctionType (ScalarDecl.parameters [d,d]) false result.type)

namespace Prepared
variable (h : Prepared ctx fn args out cell contents z)

/-- The return is saved before the second operand reads the new contents.
The existing input representation fixes both formal values. -/
def inputs (i : I) : ScalarDecl.Arguments [d,d]
  | ⟨0,_⟩ => d.fromStorage (z i) (h.range i)
  | ⟨1,_⟩ => d.fromStorage (h.updated i).value (h.updated i).range

variable {J : Type w} {result : ScalarDecl} {vs : J → ScalarDecl.Arguments [d,d]}
    {y' : J → result.Value} (consumer : ScalarDecl.Body [d,d] result vs y')
    (ref : Consumer scope d result)

def operands (fn : FunctionRef scope d) (args : Actuals scope d I) (j : Fin [d,d].length) :
    CExpr (ScopedDraft scope) ([d,d].get j).type :=
  match j with
  | ⟨0,_⟩ => args.invoke fn
  | ⟨1,_⟩ => (.deref args.address : CExpr (ScopedDraft scope) d.type)

def application (fn : FunctionRef scope d) (args : Actuals scope d I)
    (ready : consumer.Prepared (ctx.forParameters ([d,d].map ScalarDecl.type)).forReturn) :=
  (CFunc.withParameters consumer ready).invoke ref rfl
    (parameterTerms id [d,d] (operands fn args))

abbrev Both (ctx : ScopedDraft scope) (fn : FunctionRef scope d)
    (args : Actuals scope d I) :=
  CExpr.SequenceProof ctx (args.invoke fn) none (.deref args.address) none

theorem readAfter (both : Both ctx fn args) :
    args.path.PreparedRead ctx args.env (args.start cell) h.updated := by
  refine ⟨⟨h.domain,h.defined.separate,?_⟩,h.validAfter,both.second⟩
  intro i
  simp only [updated,Int.toNat_natCast]
  exact h.defined.run i

/-- The input map allows a consumer defined on any domain which contains
the exact converted pair. The caller checks the entire nested invocation. -/
structure Applied (h : Prepared ctx fn args out cell contents z)
    (consumer : ScalarDecl.Body [d,d] result vs y') (ref : Consumer scope d result)
    (input : I → J) : Prop where
  distinct : fn.toNat ≠ ref.toNat
  actual : ∀ i, vs (input i) = h.inputs i
  both : Both ctx fn args
  ready : consumer.Prepared (ctx.forParameters ([d,d].map ScalarDecl.type)).forReturn
  accounted : (CFunc.withParameters consumer ready).Accounted ctx ref.toNat
  resources : CExpr.ResourceProof ctx (application consumer ref fn args (ctx := ctx) ready)

theorem application_costs (fn : FunctionRef scope d)
    (args : Actuals scope d I)
    (ready : consumer.Prepared (ctx.forParameters ([d,d].map ScalarDecl.type)).forReturn) (n : Nat) :
    let a := application consumer ref fn args (ctx := ctx) ready
    exprTimeFn a n = args.work + args.readWork + (exprTimeFn consumer.term.expr 0 + 1) + 1 ∧ exprMemFn a n = 2 := by
  change exprTimeFn (args.invoke fn) n + (exprTimeFn (.deref args.address) n + 0) +
    CFunc.returnWork consumer.term.expr n + 1 = _ ∧
    max (exprMemFn (args.invoke fn) n)
      (max (exprMemFn (.deref args.address) n) (CFunc.returnCells consumer.term.expr n)) = 2
  rw [(args.costs fn n).1,(args.costs fn n).2,(args.read_costs n).1,(args.read_costs n).2]
  rw [(consumer.return_costs n).1,(consumer.return_costs n).2.1]
  exact ⟨rfl,rfl⟩

theorem consume (h : Prepared ctx fn args out cell contents z)
    (consumer : ScalarDecl.Body [d,d] result vs y') (ref : Consumer scope d result)
    (input : I → J) (both : Both ctx fn args)
    (ready : consumer.Prepared (ctx.forParameters ([d,d].map ScalarDecl.type)).forReturn)
    (actual : ∀ i, vs (input i) = h.inputs i := by intro; rfl)
    (distinct : fn.toNat ≠ ref.toNat := by decide)
    (paid : (CFunc.withParameters consumer ready).Accounted ctx ref.toNat := by exact sourceCosts)
    (resources : CExpr.ResourceProof ctx (application consumer ref fn args (ctx := ctx) ready) :=
      by exact sourceResources) :
    h.Applied consumer ref input :=
  ⟨distinct,actual,both,ready,paid,resources⟩

theorem consumeConstant (h : Prepared (CExpr.constantLimits scope) fn args out cell contents z)
    (consumer : ScalarDecl.Body [d,d] result vs y') (ref : Consumer scope d result)
    (input : I → J) (actual : ∀ i, vs (input i) = h.inputs i := by intro; rfl)
    (distinct : fn.toNat ≠ ref.toNat := by decide) :
    h.Applied consumer ref input := by
  letI : Nonempty J := h.domain.elim fun i => ⟨input i⟩
  have ready := consumer.prepareReturnConstant
  refine ⟨distinct,actual,h.resources.seqConstant (CExpr.constantResources args.read_costs),
    ready,trivial,CExpr.fixedResources (fun n => ?_)⟩
  have cost := application_costs consumer ref fn args (ctx := CExpr.constantLimits scope) ready
  exact ⟨(cost n).1.trans (cost 0).1.symm,(cost n).2.trans (cost 0).2.symm⟩


namespace Applied
variable {h : Prepared ctx fn args out cell contents z}
    {consumer : ScalarDecl.Body [d,d] result vs y'} {ref : Consumer scope d result}
    {input : I → J} (a : h.Applied consumer ref input)

def source (a : h.Applied consumer ref input) :=
  application consumer ref fn args (ctx := ctx) a.ready

theorem costs (n : Nat) :
    exprTimeFn a.source n = args.work + args.readWork + (exprTimeFn consumer.term.expr 0 + 1) + 1 ∧
      exprMemFn a.source n = 2 :=
  application_costs consumer ref fn args (ctx := ctx) a.ready n

/-- The source declaration order is parent first. The two pure
computations contribute no other calls, even in skipped branches. -/
theorem call_sites :
    let f := CFunc.withParameters consumer a.ready
    exprCalls a.source = [⟨ref.toNat,f.signature,f.declaredTime,f.declaredMem⟩,site fn] := by
  intro f
  change (⟨ref.toNat,f.signature,f.declaredTime,f.declaredMem⟩ : CallSite) ::
    (exprCalls (args.invoke fn) ++ (exprCalls args.address ++ [])) = _
  rw [args.call_sites fn,args.path.no_calls]
  rfl

/-- The address is computed twice on the same bindings. The actual
guard selects the same path for both operands. The two activations
each use both parameter cells, with no overlap in their lifetimes. -/
theorem usage_of_path (i : I) (n w : Nat)
    (path : args.path.pathCost (args.env i) n w 0) :
    let write := w + exprTimeFn args.scalar 0 + 7 + 1
    let work := write + (w + 1) + (exprTimeFn consumer.term.expr 0 + 1) + 1
    (args.invoke fn).usage n write 2 ∧
    a.source.usage n work 2 ∧ work ≤ exprTimeFn a.source n := by
  intro write work
  have addr := args.path.pathCost_subset _ _ path
  have call := args.usage_of_path fn i n w path
  let f := CFunc.withParameters consumer a.ready
  let final := exprTimeFn consumer.term.expr 0 + 1
  have run : f.usage n final 2 := ((consumer.return_costs n).2.2 _ _).mpr ⟨rfl,rfl⟩
  have paid := (f.usage_fits n).2 run
  have complete : a.source.usage n work 2 := by
    change ((args.invoke fn).usage n).seq (((args.address.usage n).seq .unit).seq
      (.call (f.declaredTime n) (f.declaredMem n))) work 2
    exact ⟨write,2,w+1+(final+1),2,call,⟨w+1,0,final+1,2,
      ⟨_,_,1,0,addr,⟨rfl,rfl⟩,rfl,rfl⟩,⟨_,_,1,0,paid,⟨rfl,rfl⟩,rfl,rfl⟩,rfl,rfl⟩,
      by unfold work final; omega,rfl⟩
  exact ⟨call,complete,((a.source.usage_fits n).2 complete).1⟩

theorem selected_usage (i : I) :
    ∃ w, ∀ n, args.path.pathCost (args.env i) n = CExpr.Usage.exactCost w 0 ∧
      a.source.usage n (w + exprTimeFn args.scalar 0 + 7 + 1 + (w + 1) +
        (exprTimeFn consumer.term.expr 0 + 1) + 1) 2 := by
  obtain ⟨_,ev⟩ := h.defined.run i
  obtain ⟨w,exactPath⟩ := ev.exactPath
  exact ⟨w,fun n => ⟨exactPath n,(a.usage_of_path i n w
    (by rw [exactPath]; exact ⟨rfl,rfl⟩)).2.1⟩⟩

/-- Once the input map and body have been justified, these bounds
characterize admission in a context with fixed work and cell limits.
The writer releases its parameter frame before the consumer enters. -/
theorem fits_iff (a : h.Applied consumer ref input) (work cells : Nat) :
    (∃ next : Prepared ((ScopedDraft.empty scope).requiring
      (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)) fn args out cell contents z,
      next.Applied consumer ref input) ↔
      args.work + args.readWork + (exprTimeFn consumer.term.expr 0 + 1) + 1 ≤ work ∧ 2 ≤ cells := by
  constructor
  · rintro ⟨_,extended⟩
    have enough := ((ScopedDraft.standardAdmits_iff _ _).mp extended.resources.accepted).2 0
    change exprTimeFn extended.source 0 ≤ work ∧ exprMemFn extended.source 0 ≤ cells at enough
    rw [(extended.costs 0).1,(extended.costs 0).2] at enough
    exact enough
  · rintro ⟨w,c⟩
    let cap := (ScopedDraft.empty scope).requiring
      (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)
    have paid : CExpr.ResourceProof cap (args.invoke fn) := by
      refine .derive ((ScopedDraft.standardAdmits_iff _ _).mpr ⟨trivial,?_⟩)
      intro n
      change exprTimeFn _ n ≤ work ∧ exprMemFn _ n ≤ cells
      rw [(args.costs fn n).1,(args.costs fn n).2]
      exact ⟨by omega,c⟩
    have reload : CExpr.ResourceProof cap (.deref args.address) := by
      refine .derive ((ScopedDraft.standardAdmits_iff _ _).mpr ⟨trivial,?_⟩)
      intro n
      change exprTimeFn _ n ≤ work ∧ exprMemFn _ n ≤ cells
      rw [(args.read_costs n).1,(args.read_costs n).2]
      exact ⟨by omega,Nat.zero_le _⟩
    have next : Prepared cap fn args out cell contents z :=
      ⟨h.domain,h.actuals,h.valid,h.range,
        paid,trivial⟩
    have ready : consumer.Prepared (cap.forParameters ([d,d].map ScalarDecl.type)).forReturn :=
      (consumer.return_fits_iff work cells).mpr ⟨a.ready.domain,by omega,c⟩
    refine ⟨next,a.distinct,a.actual,
      paid.seq reload ⟨trivial,fun n => ?_⟩,
      ready,trivial,.derive ((ScopedDraft.standardAdmits_iff _ _).mpr ⟨trivial,fun n => ?_⟩)⟩
    · change ((args.invoke fn).resource CExpr.work).val n +
        ((CExpr.deref args.address).resource CExpr.work).val n ≤ work ∧
        max (((args.invoke fn).resource CExpr.scratch).val n)
          (((CExpr.deref args.address).resource CExpr.scratch).val n) ≤ cells
      rw [((args.invoke fn).standard n).1,((args.invoke fn).standard n).2,
        ((CExpr.deref args.address).standard n).1,((CExpr.deref args.address).standard n).2,
        (args.costs fn n).1,(args.costs fn n).2,(args.read_costs n).1,(args.read_costs n).2]
      exact ⟨by omega,c⟩
    change exprTimeFn a.source n ≤ work ∧ exprMemFn a.source n ≤ cells
    rw [(a.costs n).1,(a.costs n).2]
    exact ⟨w,c⟩

variable {R : Type} [CResourceType R] [CResource R] (base : SourceCharges R)

/-- Both internal bodies are call-free. The caller prices each at its
own typed slot and charges a separate dispatch for each invocation. -/
def prices (a : h.Applied consumer ref input) (base : SourceCharges R) : SourceCharges R :=
  {base with invoke := fun scope slot =>
    if slot.slot = ref.toNat then (CFunc.withParameters consumer a.ready).price .parameters base
    else (WriteThrough.prices fn base).invoke scope slot}

theorem writer_price : (a.prices base).invoke scope (site fn) = charges d (a.prices base) := by
  dsimp only [prices,site]
  rw [ite_eq_right a.distinct]
  exact (priced fn base).symm

theorem consumer_price :
    let f := CFunc.withParameters consumer a.ready
    (a.prices base).invoke scope ⟨ref.toNat,f.signature,f.declaredTime,f.declaredMem⟩ =
      f.price .parameters (a.prices base) := by
  dsimp only [prices]
  rw [ite_eq_left rfl]
  exact congrArg (fun c => CResource.seqCombine c (base.returning 2))
    (consumer.term.expr.resource_no_calls base (a.prices base).invoke consumer.term.no_calls).symm

/-- Each required bound refers to source operations. A client adding
a resource need not postulate either function's price or linkage. -/
theorem limiting_iff (law : SourceLaw R) (limit : R) :
    (∃ next : Prepared (ctx.limiting (a.prices base) law limit) fn args out cell contents z,
      next.Applied consumer ref input) ↔
      law.covers ((args.invoke fn).operationCharges none (a.prices base)) limit ∧
      law.covers ((CExpr.deref args.address).operationCharges none (a.prices base)) limit ∧
      law.covers (a.both.charges (a.prices base)) limit ∧
      law.covers (consumer.term.expr.operationCharges none (a.prices base)) limit ∧
      law.covers ((CFunc.withParameters consumer a.ready).price .parameters (a.prices base)) limit ∧
      law.covers (a.source.operationCharges none (a.prices base)) limit := by
  constructor
  · rintro ⟨next,ext⟩
    exact ⟨next.resources.additional.2,ext.both.second.additional.2,ext.both.additional.2,
      ext.ready.resources.additional.1.2,ext.ready.resources.additional.2.2,ext.resources.additional.2⟩
  · rintro ⟨writer,read,both,expr,activation,whole⟩
    have next : Prepared (ctx.limiting (a.prices base) law limit) fn args out cell contents z :=
      ⟨h.domain,h.actuals,h.valid,h.range,
        .derive h.resources.accepted ⟨h.resources.additional,writer⟩,
        h.accounted,by rw [a.writer_price]; exact law.refl _⟩
    have ready : consumer.Prepared
        ((ctx.limiting (a.prices base) law limit).forParameters ([d,d].map ScalarDecl.type)).forReturn :=
      ⟨.derive a.ready.resources.accepted
        ⟨⟨a.ready.resources.additional.1,expr⟩,a.ready.resources.additional.2,activation⟩,a.ready.domain⟩
    refine ⟨next,a.distinct,a.actual,
      ⟨next.resources,.derive a.both.second.accepted ⟨a.both.second.additional,read⟩,
        a.both.accepted,a.both.additional,both⟩,ready,
      ⟨a.accounted,?_⟩,.derive a.resources.accepted ⟨a.resources.additional,whole⟩⟩
    have price := a.consumer_price base
    dsimp only at price
    exact price.symm ▸ law.refl _

end Applied

section Successive
variable {rhs : CheckedScalarExpr (ScopedDraft scope) env d val .x86_64}
    {addr : CExpr (ScopedDraft scope) (CPointerType d.type)}
    {otherLen : I → Int} {start : I → Nat} {value : I → d.Value}
    {other : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,otherLen i⟩}
    {second : ∀ i, Fin (otherLen i).toNat} {q : Pointer d addr}
    {arg : CheckedScalarExpr (ScopedDraft scope) env d value .x86_64}

/-- Both operands use the same caller bindings and writer declaration.
Only the roots have to agree at a shared slot. The selected cells may
coincide on some inputs and differ on others. -/
structure ThenWrite
    (h : Prepared ctx fn (.computed path first rhs) out cell contents z)
    (q : Pointer d addr) (start : I → Nat)
    (arg : CheckedScalarExpr (ScopedDraft scope) env d value .x86_64)
    (other : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,otherLen i⟩)
    (second : ∀ i, Fin (otherLen i).toNat) : Prop where
  defined : q.Defined env other start (fun i => (second i).val)
  roots : ∀ i, path.RootsAgree env out first q other start i
  both : CExpr.SequenceProof ctx ((Actuals.computed path first rhs).invoke fn) none
    ((Actuals.computed q start arg).invoke fn) none

theorem againConstant
    (h : Prepared (CExpr.constantLimits scope) fn (.computed path first rhs) out cell contents z)
    (defined : q.Defined env other start (fun i => (second i).val))
    (arg : CheckedScalarExpr (ScopedDraft scope) env d value .x86_64)
    (roots : ∀ i, path.RootsAgree env out first q other start i) :
    h.ThenWrite q start arg other second :=
  ⟨defined,roots,h.resources.seqConstant (computeConstant fn defined h.validAfter arg).resources⟩

namespace ThenWrite
variable {h : Prepared ctx fn (.computed path first rhs) out cell contents z}
    (use : h.ThenWrite q start arg other second)

/-- Supply the first post-state as the second pre-state. No second
initialization assumption or additional function contract is needed. -/
theorem next (use : h.ThenWrite q start arg other second) :
    Prepared ctx fn (.computed q start arg) other second (fun i => (h.updated i).contents)
      (fun i => d.stored (value i)) :=
  compute ctx fn use.defined h.validAfter arg use.both.second h.accounted

def remaining (_ : h.ThenWrite q start arg other second) (i : I) :=
  if (out i).id = (other i).id ∧ (cell i).val = (second i).val then d.stored (value i) else z i

theorem known (i : I) :
    (use.next.updated i).contents (out i).id (cell i).val = some (use.remaining i) := by
  simp only [updated,Heap.write,remaining,ite_true,and_self]
  split <;> rfl

theorem observed (i : I) :
    read? (use.next.updated i).contents (out i) (cell i).val = some (use.remaining i) ∧
    read? (use.next.updated i).contents (other i) (second i).val = some (d.stored (value i)) :=
  ⟨read_some.mpr ⟨cell i,rfl,use.known i⟩,(use.next.updated i).read⟩

theorem costs (n : Nat) :
    use.both.time.val n = (Actuals.computed path first rhs).work + (Actuals.computed q start arg).work ∧
    use.both.cells.val n = 2 := by
  let a := Actuals.computed path first rhs
  let b := Actuals.computed q start arg
  change ((a.invoke fn).resource CExpr.work).val n + ((b.invoke fn).resource CExpr.work).val n = _ ∧
    max (((a.invoke fn).resource CExpr.scratch).val n) (((b.invoke fn).resource CExpr.scratch).val n) = 2
  rw [((a.invoke fn).standard n).1,((a.invoke fn).standard n).2,
    ((b.invoke fn).standard n).1,((b.invoke fn).standard n).2,
    (a.costs fn n).1,(a.costs fn n).2,(b.costs fn n).1,(b.costs fn n).2]
  exact ⟨rfl,rfl⟩

include use in
/-- Both branches are chosen on the original caller bindings. Each
invocation pays only for the path taken in that operand. -/
theorem selected_usage (i : I) :
    let a := Actuals.computed path first rhs
    let b := Actuals.computed q start arg
    ∃ u v, ∀ n, path.pathCost (env i) n = CExpr.Usage.exactCost u 0 ∧
      q.pathCost (env i) n = CExpr.Usage.exactCost v 0 ∧
      ((a.invoke fn).usage n).seq ((b.invoke fn).usage n)
        (u + exprTimeFn a.scalar 0 + 7 + 1 + (v + exprTimeFn b.scalar 0 + 7 + 1)) 2 := by
  intro a b
  obtain ⟨_,left⟩ := h.defined.run i
  obtain ⟨_,right⟩ := use.defined.run i
  obtain ⟨u,p⟩ := left.exactPath
  obtain ⟨v,r⟩ := right.exactPath
  refine ⟨u,v,fun n => ⟨p n,r n,_,_,_,_,a.usage_of_path fn i n u ?_,
    b.usage_of_path fn i n v ?_,rfl,rfl⟩⟩
  · exact (p n).symm ▸ (show CExpr.Usage.exactCost u 0 u 0 from ⟨rfl,rfl⟩)
  · exact (r n).symm ▸ (show CExpr.Usage.exactCost v 0 v 0 from ⟨rfl,rfl⟩)

include use in
theorem fits_iff (work cells : Nat) :
    (∃ prev : Prepared ((ScopedDraft.empty scope).requiring
      (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)) fn (.computed path first rhs) out cell contents z,
      prev.ThenWrite q start arg other second) ↔
      (Actuals.computed path first rhs).work + (Actuals.computed q start arg).work ≤ work ∧ 2 ≤ cells := by
  constructor
  · rintro ⟨_,admitted⟩
    have bounds := admitted.both.admission.1.2 0
    rw [(admitted.costs 0).1,(admitted.costs 0).2] at bounds
    exact bounds
  · rintro ⟨w,c⟩
    let cap := (ScopedDraft.empty scope).requiring
      (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)
    have paid (a : Actuals scope d I) (le : a.work ≤ work) : CExpr.ResourceProof cap (a.invoke fn) := by
      refine .derive ((ScopedDraft.standardAdmits_iff _ _).mpr ⟨trivial,fun n => ?_⟩)
      change exprTimeFn _ n ≤ work ∧ exprMemFn _ n ≤ cells
      rw [(a.costs fn n).1,(a.costs fn n).2]
      exact ⟨le,c⟩
    have prev : Prepared cap fn (.computed path first rhs) out cell contents z :=
      ⟨h.domain,h.actuals,h.valid,h.range,paid _ (by omega),trivial⟩
    refine ⟨prev,use.defined,use.roots,prev.resources.seq (paid _ (by omega)) ⟨trivial,fun n => ?_⟩⟩
    change use.both.time.val n ≤ work ∧ use.both.cells.val n ≤ cells
    rw [(use.costs n).1,(use.costs n).2]
    exact ⟨w,c⟩

variable {R : Type} [CResourceType R] [CResource R]

/-- The same slot is priced once. Its charge enters the sequence twice,
with a separate address and value expression on each use. -/
theorem limiting_iff (base : SourceCharges R) (law : SourceLaw R) (limit : R) :
    (∃ prev : Prepared (ctx.limiting (prices fn base) law limit) fn (.computed path first rhs)
      out cell contents z, prev.ThenWrite q start arg other second) ↔
      law.covers (((Actuals.computed path first rhs).invoke fn).operationCharges none (prices fn base)) limit ∧
      law.covers (((Actuals.computed q start arg).invoke fn).operationCharges none (prices fn base)) limit ∧
      law.covers (use.both.charges (prices fn base)) limit := by
  constructor
  · rintro ⟨prev,admitted⟩
    exact ⟨prev.resources.additional.2,admitted.both.second.additional.2,admitted.both.additional.2⟩
  · rintro ⟨one,two,total⟩
    have prev : Prepared (ctx.limiting (prices fn base) law limit) fn (.computed path first rhs)
        out cell contents z :=
      ⟨h.domain,h.actuals,h.valid,h.range,.derive h.resources.accepted ⟨h.resources.additional,one⟩,
        h.accounted,by rw [← priced fn base]; exact law.refl _⟩
    exact ⟨prev,use.defined,use.roots,prev.resources,
      .derive use.both.second.accepted ⟨use.both.second.additional,two⟩,
      use.both.accepted,use.both.additional,total⟩

end ThenWrite
end Successive

end Prepared
end Heap.WriteThrough
end LeanC.Native
