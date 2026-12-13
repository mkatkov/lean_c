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

def terms (p : CVarRef (ScopedDraft scope) (CPointerType d.type))
    (v : CVarRef (ScopedDraft scope) d.type) (i : Fin (slots d).length) :
    @CExpr (ScopedDraft scope) _ ((slots d).get i) ((params d).witnessAt i) :=
  match i with
  | ⟨0,_⟩ => (.var p : CExpr (ScopedDraft scope) (CPointerType d.type))
  | ⟨1,_⟩ => (.var v : CExpr (ScopedDraft scope) d.type)

def call (fn : FunctionRef scope d) (p : CVarRef (ScopedDraft scope) (CPointerType d.type))
    (v : CVarRef (ScopedDraft scope) d.type) : CExpr (ScopedDraft scope) d.type :=
  .invoke fn (terms p v) (time d) (cells d)

theorem bounds (fn : FunctionRef scope d) (p : CVarRef (ScopedDraft scope) (CPointerType d.type))
    (v : CVarRef (ScopedDraft scope) d.type) (n : Nat) :
    time d n = 7 ∧ cells d n = 2 ∧
    exprTimeFn (call fn p v) n = 10 ∧ exprMemFn (call fn p v) n = 2 := ⟨rfl,rfl,rfl,rfl⟩

def site (fn : FunctionRef scope d) : CallSite :=
  ⟨fn.toNat,CFunctionType (params d) false d.type,time d,cells d⟩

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
    (p : CVarRef (ScopedDraft scope) (CPointerType d.type)) (v : CVarRef (ScopedDraft scope) d.type)
    {heap : I → CHeap scalarTarget} {len : I → Int}
    (out : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩) (cell : ∀ i, Fin (len i).toNat)
    (contents : I → Contents) (z : I → Int) : Prop where
  domain : Nonempty I
  apart : p.toNat ≠ v.toNat
  valid : ∀ i, ValidContents (heap i) (contents i)
  range : ∀ i, scalarRange d.kind (z i)
  resources : CExpr.ResourceProof ctx (call fn p v)
  accounted : ctx.coversCall scope (site fn) (charges d)

theorem prepare [Nonempty I] (ctx : ScopedDraft scope) (fn : FunctionRef scope d)
    (p : CVarRef (ScopedDraft scope) (CPointerType d.type)) (v : CVarRef (ScopedDraft scope) d.type)
    (out : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩) (cell : ∀ i, Fin (len i).toNat)
    (valid : ∀ i, ValidContents (heap i) (contents i))
    (range : ∀ i, scalarRange d.kind (z i)) (apart : p.toNat ≠ v.toNat := by decide)
    (resources : CExpr.ResourceProof ctx (call fn p v) := by exact sourceResources)
    (accounted : ctx.coversCall scope (site fn) (charges d) := by exact sourceCosts) :
    Prepared ctx fn p v out cell contents z :=
  ⟨inferInstance,apart,valid,range,resources,accounted⟩

theorem prepareConstant [Nonempty I] (fn : FunctionRef scope d)
    (p : CVarRef (ScopedDraft scope) (CPointerType d.type)) (v : CVarRef (ScopedDraft scope) d.type)
    (out : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩) (cell : ∀ i, Fin (len i).toNat)
    (valid : ∀ i, ValidContents (heap i) (contents i))
    (range : ∀ i, scalarRange d.kind (z i)) (apart : p.toNat ≠ v.toNat := by decide) :
    Prepared (CExpr.constantLimits scope) fn p v out cell contents z :=
  ⟨inferInstance,apart,valid,range,CExpr.fixedResources (fun _ => ⟨rfl,rfl⟩),trivial⟩

def Prepared.updated (h : Prepared ctx fn p v out cell contents z) (i : I) : Input d :=
  ⟨heap i,len i,out i,write (contents i) (out i) (cell i) (z i),(cell i).val,z i,
    read_write _ _ _ _,h.range i⟩

theorem Prepared.validAfter (h : Prepared ctx fn p v out cell contents z) (i : I) :
    ValidContents (heap i) (h.updated i).contents :=
  ValidContents.write (h.valid i) (out i) (cell i) (h.range i)


abbrev Consumer (scope : List Type) (d result : ScalarDecl) :=
  CVarRef (ScopedDraft scope) (CFunctionType (ScalarDecl.parameters [d,d]) false result.type)

namespace Prepared
variable (h : Prepared ctx fn p v out cell contents z)

/-- The return is saved before the second operand reads the new contents.
The existing input representation fixes both formal values. -/
def inputs (i : I) : ScalarDecl.Arguments [d,d]
  | ⟨0,_⟩ => d.fromStorage (z i) (h.range i)
  | ⟨1,_⟩ => d.fromStorage (h.updated i).value (h.updated i).range

variable {J : Type w} {result : ScalarDecl} {vs : J → ScalarDecl.Arguments [d,d]}
    {y' : J → result.Value} (consumer : ScalarDecl.Body [d,d] result vs y')
    (ref : Consumer scope d result)

def operands (fn : FunctionRef scope d) (p : CVarRef (ScopedDraft scope) (CPointerType d.type))
    (v : CVarRef (ScopedDraft scope) d.type) (j : Fin [d,d].length) :
    CExpr (ScopedDraft scope) ([d,d].get j).type :=
  match j with
  | ⟨0,_⟩ => call fn p v
  | ⟨1,_⟩ => (.deref (.var p) : CExpr (ScopedDraft scope) d.type)

def application (fn : FunctionRef scope d) (p : CVarRef (ScopedDraft scope) (CPointerType d.type))
    (v : CVarRef (ScopedDraft scope) d.type)
    (ready : consumer.Prepared (ctx.forParameters ([d,d].map ScalarDecl.type)).forReturn) :=
  (CFunc.withParameters consumer ready).invoke ref rfl
    (parameterTerms id [d,d] (operands fn p v))

abbrev Both (ctx : ScopedDraft scope) (fn : FunctionRef scope d)
    (p : CVarRef (ScopedDraft scope) (CPointerType d.type)) (v : CVarRef (ScopedDraft scope) d.type) :=
  CExpr.SequenceProof ctx (call fn p v) none (.deref (.var p)) none

/-- The input map allows a consumer defined on any domain which contains
the exact converted pair. The caller checks the entire nested invocation. -/
structure Applied (h : Prepared ctx fn p v out cell contents z)
    (consumer : ScalarDecl.Body [d,d] result vs y') (ref : Consumer scope d result)
    (input : I → J) : Prop where
  distinct : fn.toNat ≠ ref.toNat
  actual : ∀ i, vs (input i) = h.inputs i
  both : Both ctx fn p v
  ready : consumer.Prepared (ctx.forParameters ([d,d].map ScalarDecl.type)).forReturn
  accounted : (CFunc.withParameters consumer ready).Accounted ctx ref.toNat
  resources : CExpr.ResourceProof ctx (application consumer ref fn p v (ctx := ctx) ready)

theorem application_costs (fn : FunctionRef scope d)
    (p : CVarRef (ScopedDraft scope) (CPointerType d.type)) (v : CVarRef (ScopedDraft scope) d.type)
    (ready : consumer.Prepared (ctx.forParameters ([d,d].map ScalarDecl.type)).forReturn) (n : Nat) :
    let a := application consumer ref fn p v (ctx := ctx) ready
    exprTimeFn a n = 12 + (exprTimeFn consumer.term.expr 0 + 1) + 1 ∧ exprMemFn a n = 2 := by
  change 12 + CFunc.returnWork consumer.term.expr n + 1 = _ ∧
    max 2 (max 0 (CFunc.returnCells consumer.term.expr n)) = 2
  rw [(consumer.return_costs n).1,(consumer.return_costs n).2.1]
  exact ⟨rfl,rfl⟩

theorem consume (h : Prepared ctx fn p v out cell contents z)
    (consumer : ScalarDecl.Body [d,d] result vs y') (ref : Consumer scope d result)
    (input : I → J) (both : Both ctx fn p v)
    (ready : consumer.Prepared (ctx.forParameters ([d,d].map ScalarDecl.type)).forReturn)
    (actual : ∀ i, vs (input i) = h.inputs i := by intro; rfl)
    (distinct : fn.toNat ≠ ref.toNat := by decide)
    (paid : (CFunc.withParameters consumer ready).Accounted ctx ref.toNat := by exact sourceCosts)
    (resources : CExpr.ResourceProof ctx (application consumer ref fn p v (ctx := ctx) ready) :=
      by exact sourceResources) :
    h.Applied consumer ref input :=
  ⟨distinct,actual,both,ready,paid,resources⟩

theorem consumeConstant (h : Prepared (CExpr.constantLimits scope) fn p v out cell contents z)
    (consumer : ScalarDecl.Body [d,d] result vs y') (ref : Consumer scope d result)
    (input : I → J) (actual : ∀ i, vs (input i) = h.inputs i := by intro; rfl)
    (distinct : fn.toNat ≠ ref.toNat := by decide) :
    h.Applied consumer ref input := by
  letI : Nonempty J := h.domain.elim fun i => ⟨input i⟩
  have ready := consumer.prepareReturnConstant
  refine ⟨distinct,actual,h.resources.seqConstant (CExpr.fixedResources fun _ => ⟨rfl,rfl⟩),
    ready,trivial,CExpr.fixedResources (fun n => ?_)⟩
  have cost := application_costs consumer ref fn p v (ctx := CExpr.constantLimits scope) ready
  exact ⟨(cost n).1.trans (cost 0).1.symm,(cost n).2.trans (cost 0).2.symm⟩


namespace Applied
variable {h : Prepared ctx fn p v out cell contents z}
    {consumer : ScalarDecl.Body [d,d] result vs y'} {ref : Consumer scope d result}
    {input : I → J} (a : h.Applied consumer ref input)

def source (a : h.Applied consumer ref input) :=
  application consumer ref fn p v (ctx := ctx) a.ready

theorem costs (n : Nat) :
    exprTimeFn a.source n = 12 + (exprTimeFn consumer.term.expr 0 + 1) + 1 ∧
      exprMemFn a.source n = 2 :=
  application_costs consumer ref fn p v (ctx := ctx) a.ready n

/-- Once the input map and body have been justified, these bounds
characterize admission in a context with fixed work and cell limits.
The writer releases its parameter frame before the consumer enters. -/
theorem fits_iff (a : h.Applied consumer ref input) (work cells : Nat) :
    (∃ next : Prepared ((ScopedDraft.empty scope).requiring
      (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)) fn p v out cell contents z,
      next.Applied consumer ref input) ↔
      12 + (exprTimeFn consumer.term.expr 0 + 1) + 1 ≤ work ∧ 2 ≤ cells := by
  constructor
  · rintro ⟨_,extended⟩
    have enough := ((ScopedDraft.standardAdmits_iff _ _).mp extended.resources.accepted).2 0
    change exprTimeFn extended.source 0 ≤ work ∧ exprMemFn extended.source 0 ≤ cells at enough
    rw [(extended.costs 0).1,(extended.costs 0).2] at enough
    exact enough
  · rintro ⟨w,c⟩
    let cap := (ScopedDraft.empty scope).requiring
      (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)
    have next : Prepared cap fn p v out cell contents z :=
      ⟨h.domain,h.apart,h.valid,h.range,
        .derive ⟨trivial,fun _ => ⟨show 10 ≤ work by omega,c⟩⟩,trivial⟩
    have ready : consumer.Prepared (cap.forParameters ([d,d].map ScalarDecl.type)).forReturn :=
      (consumer.return_fits_iff work cells).mpr ⟨a.ready.domain,by omega,c⟩
    refine ⟨next,a.distinct,a.actual,
      next.resources.seq (.derive ⟨trivial,fun _ => ⟨show 2 ≤ work by omega,Nat.zero_le _⟩⟩)
        ⟨trivial,fun _ => ⟨show 12 ≤ work by omega,c⟩⟩,
      ready,trivial,.derive ((ScopedDraft.standardAdmits_iff _ _).mpr ⟨trivial,fun n => ?_⟩)⟩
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
    (∃ next : Prepared (ctx.limiting (a.prices base) law limit) fn p v out cell contents z,
      next.Applied consumer ref input) ↔
      law.covers ((call fn p v).operationCharges none (a.prices base)) limit ∧
      law.covers ((CExpr.deref (.var p)).operationCharges none (a.prices base)) limit ∧
      law.covers (a.both.charges (a.prices base)) limit ∧
      law.covers (consumer.term.expr.operationCharges none (a.prices base)) limit ∧
      law.covers ((CFunc.withParameters consumer a.ready).price .parameters (a.prices base)) limit ∧
      law.covers (a.source.operationCharges none (a.prices base)) limit := by
  constructor
  · rintro ⟨next,ext⟩
    exact ⟨next.resources.additional.2,ext.both.second.additional.2,ext.both.additional.2,
      ext.ready.resources.additional.1.2,ext.ready.resources.additional.2.2,ext.resources.additional.2⟩
  · rintro ⟨writer,read,both,expr,activation,whole⟩
    have next : Prepared (ctx.limiting (a.prices base) law limit) fn p v out cell contents z :=
      ⟨h.domain,h.apart,h.valid,h.range,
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
end Prepared
end Heap.WriteThrough
end LeanC.Native
