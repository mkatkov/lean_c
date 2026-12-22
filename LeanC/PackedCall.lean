import LeanC.PackedStore
import LeanC.IntegerPair

namespace LeanC.Native.Aggregate.FieldAccess
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel LeanC.Native.IntegerCall

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef (ScopedDraft scope) S} {source : CExpr (ScopedDraft scope) α}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {dst : IntKind} {w : Nat}
    {field : FieldAccess base source path u' tag v ds (.sliceRead dst w)}
    {sz : CIntSize} {sg : Bool} {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {tree : Control a} {bindings : I → IntegerBindings} {k r : IntKind}
    {x y raw : I → Int} {callee : Callee scope k r} {body : Body k r x y}

/-- A packed write reads the old carrier before replacing only its
selected bits. The assignment includes the call and its arguments. -/
structure PreparedCallUpdate (ctx : ScopedDraft scope)
    (_field : FieldAccess base source path u' tag v ds (.sliceRead dst w))
    (raw : I → Int) (tree : Control a) (bindings : I → IntegerBindings) (x : I → Int)
    (callee : Callee scope k r) (body : Body k r x y) : Prop where
  call : Prepared ctx tree bindings x callee body
  initialized : ∀ i, rawRange (.sliceRead dst w) (raw i)
  resources : CExpr.ResourceProof ctx source (storeRhs (invoke callee a body))

theorem prepareCallUpdate (field : FieldAccess base source path u' tag v ds (.sliceRead dst w))
    (raw : I → Int) (init : ∀ i, rawRange (.sliceRead dst w) (raw i))
    (call : Prepared ctx tree bindings x callee body)
    (resources : CExpr.ResourceProof ctx source (storeRhs (invoke callee a body)) :=
      by exact sourceResources) :
    field.PreparedCallUpdate ctx raw tree bindings x callee body := ⟨call,init,resources⟩

theorem prepareCallUpdateConstant (field : FieldAccess base source path u' tag v ds (.sliceRead dst w))
    (raw : I → Int) (init : ∀ i, rawRange (.sliceRead dst w) (raw i))
    (call : Prepared (CExpr.constantLimits scope) tree bindings x callee body) :
    field.PreparedCallUpdate (CExpr.constantLimits scope) raw tree bindings x callee body := by
  refine ⟨call,init,CExpr.fixedAssignment (fun n =>
    ⟨(field.constant n).1,(field.constant n).2.trans (field.constant 0).2.symm⟩) ?_⟩
  intro n
  rw [(charges tree callee body n 0).1,(charges tree callee body 0 0).1,(tree.constant n).1,
    (charges tree callee body n 0).2,(charges tree callee body 0 0).2]
  exact ⟨rfl,rfl⟩

theorem PreparedCallUpdate.reload (h : field.PreparedCallUpdate ctx raw tree bindings x callee body)
    (resources : CExpr.ResourceProof ctx source := by exact sourceResources) :
    field.PreparedRead ctx (field.updated raw y) (fun i => windowValue dst.signed w (y i)) :=
  field.afterUpdate y h.call.arg.domain h.initialized resources

variable {β : Type} [IsCType β] {next : CExpr (ScopedDraft scope) β} {steps : List Nat}
    {j : IntKind} {n : Nat} {other : FieldAccess base next steps u' tag v ds (.sliceRead j n)}
    {sz' : CIntSize} {sg' : Bool} {b : CExpr (ScopedDraft scope) (CIntType sz' sg')}
    {arg : Control b} {p q : IntKind} {z result : I → Int}
    {ref : Callee scope p q} {fn : Body p q z result}
    {current : I → Int}
    {first : field.PreparedCallUpdate ctx raw tree bindings x callee body}
    {second : Prepared ctx arg bindings z ref fn}

/-- Both stores must fit together. The second call must agree with
the implementation of the first when they use the same slot. -/
structure PreparedCallUpdate.ThenCall
    (first : field.PreparedCallUpdate ctx raw tree bindings x callee body)
    (other : FieldAccess base next steps u' tag v ds (.sliceRead j n))
    (second : Prepared ctx arg bindings z ref fn)
    (current : I → Int := field.updated raw y) : Prop where
  carrier : field.CarrierAfter other (field.updated raw y) current
  linked : Together first.call second
  resources : CExpr.SequenceProof ctx source (storeRhs (invoke callee a body))
    next (storeRhs (invoke ref b fn))

theorem PreparedCallUpdate.thenCall
    (first : field.PreparedCallUpdate ctx raw tree bindings x callee body)
    (other : FieldAccess base next steps u' tag v ds (.sliceRead j n))
    (second : Prepared ctx arg bindings z ref fn)
    (resources : CExpr.SequenceProof ctx source (storeRhs (invoke callee a body))
      next (storeRhs (invoke ref b fn)))
    (current : I → Int := field.updated raw y)
    (carrier : field.CarrierAfter other (field.updated raw y) current :=
      by exact .same (LeanC.Native.Aggregate.FieldAccess.sameCarrier _ _))
    (linked : Together first.call second := by exact LeanC.Native.IntegerCall.Prepared.together _ _) :
    first.ThenCall other second current := ⟨carrier,linked,resources⟩

theorem PreparedCallUpdate.ThenCall.follow (h : first.ThenCall other second current) :
    other.PreparedCallUpdate ctx current arg bindings z ref fn :=
  other.prepareCallUpdate _ (h.carrier.ranges first.initialized) second h.resources.second

section
variable {input : FieldAccess base b steps u' tag v ds (.sliceRead j n)}
    {left : Option (StoreRhs scope)}

/-- The second call reads its own field in the state after the store.
Its body is indexed by the conversion of that observation at every input.
The resource proof counts the load inside the invocation exactly once. -/
structure ReadCall (ctx : ScopedDraft scope)
    (field : FieldAccess base source path u' tag v ds (.sliceRead dst w))
    (raw y : I → Int) (left : Option (StoreRhs scope))
    (input : FieldAccess base b steps u' tag v ds (.sliceRead j n))
    (ref : Callee scope p q) (fn : Body p q z result)
    (current : I → Int := field.updated raw y) : Prop where
  carrier : field.CarrierAfter input (field.updated raw y) current
  kind : bitResultKind j n = IntKind.ofCType sz' sg'
  read : input.PreparedRead ctx current z
  accounted : (contract fn).Accounted ctx ref.toNat
  resources : CExpr.SequenceProof ctx source left (invoke ref b fn) none

theorem ReadCall.bodyReady (h : field.ReadCall ctx raw y left input ref fn current) :
    fn.scalar.Prepared (CExpr.constantLimits (parameterTypes [p])).forReturn := by
  letI := h.read.domain
  exact prepareScalarConstant fn.scalar

/-- The field observation is determined by declarations and the earlier
assignment. It cannot be chosen to make the callee precondition easier. -/
theorem ReadCall.observed (h : field.ReadCall ctx raw y left input ref fn current) (i : I) :
    z i = input.result _ (h.read.ranges i).1 :=
  Option.some.inj ((h.read.read i).symm.trans (input.result_eq _ _))

structure PreparedCallUpdate.ThenReadCall
    (first : field.PreparedCallUpdate ctx raw tree bindings x callee body)
    (input : FieldAccess base b steps u' tag v ds (.sliceRead j n))
    (ref : Callee scope p q) (fn : Body p q z result)
    (current : I → Int := field.updated raw y) : Prop where
  use : field.ReadCall ctx raw y (storeRhs (invoke callee a body)) input ref fn current
  linked : Compatible callee body ref fn

theorem PreparedCallUpdate.thenReadCall
    (first : field.PreparedCallUpdate ctx raw tree bindings x callee body)
    (input : FieldAccess base b steps u' tag v ds (.sliceRead j n))
    (ref : Callee scope p q)
    (carrier : field.CarrierAfter input (field.updated raw y) current)
    (fn : Body p q (fun i => input.result _ (carrier.ranges first.initialized i)) result)
    (kind : bitResultKind j n = IntKind.ofCType sz' sg' := by rfl)
    (linked : Compatible callee body ref fn := by first | exact .inr ⟨rfl,rfl,rfl,rfl⟩ | exact .inl (by decide))
    (read : CExpr.ResourceProof ctx b := by exact sourceResources)
    (accounted : (contract fn).Accounted ctx ref.toNat := by exact sourceCosts)
    (resources : CExpr.SequenceProof ctx source (storeRhs (invoke callee a body)) (invoke ref b fn) none :=
      by exact ⟨sourceResources,sourceResources,sourceCosts,sourceCosts⟩) :
    first.ThenReadCall input ref fn current :=
  ⟨⟨carrier,kind,carrier.read first.call.arg.domain first.initialized read,accounted,resources⟩,linked⟩

/-- A fixed declaration path and a constant first operation suffice for
a uniform bound, without unfolding either expression at a particular size. -/
theorem PreparedCallUpdate.thenReadCallConstant
    (first : field.PreparedCallUpdate (CExpr.constantLimits scope) raw tree bindings x callee body)
    (input : FieldAccess base b steps u' tag v ds (.sliceRead j n))
    (ref : Callee scope p q)
    (carrier : field.CarrierAfter input (field.updated raw y) current)
    (fn : Body p q (fun i => input.result _ (carrier.ranges first.initialized i)) result)
    (kind : bitResultKind j n = IntKind.ofCType sz' sg' := by rfl)
    (linked : Compatible callee body ref fn := by first | exact .inr ⟨rfl,rfl,rfl,rfl⟩ | exact .inl (by decide)) :
    first.ThenReadCall input ref fn current :=
  first.thenReadCall input ref carrier fn kind linked (CExpr.constantResources input.constant) (fun _ => trivial)
    (first.resources.seqConstant (fixedInvocation ref fn input.constant))

variable {d : IntegerDecl} {rhs : CheckedInteger (ScopedDraft scope) bindings d y}

theorem PreparedUpdate.thenReadCall
    (first : field.PreparedUpdate ctx raw rhs)
    (input : FieldAccess base b steps u' tag v ds (.sliceRead j n))
    (ref : Callee scope p q)
    (carrier : field.CarrierAfter input (field.updated raw y) current)
    (fn : Body p q (fun i => input.result _ (carrier.ranges first.initialized i)) result)
    (kind : bitResultKind j n = IntKind.ofCType sz' sg' := by rfl)
    (read : CExpr.ResourceProof ctx b := by exact sourceResources)
    (accounted : (contract fn).Accounted ctx ref.toNat := by exact sourceCosts)
    (resources : CExpr.SequenceProof ctx source (storeRhs rhs.term.expr) (invoke ref b fn) none :=
      by exact ⟨sourceResources,sourceResources,sourceCosts,sourceCosts⟩) :
    field.ReadCall ctx raw y (storeRhs rhs.term.expr) input ref fn current :=
  ⟨carrier,kind,carrier.read first.domain first.initialized read,accounted,resources⟩

end

end LeanC.Native.Aggregate.FieldAccess

namespace LeanC.Native.Aggregate.Packed
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel

abbrev IntTy (k : IntKind) := CIntType k.size k.signed
abbrev slots (S : Type) [IsCType S] (src : IntKind) := [CPointerType S,IntTy src]
abbrev params (S : Type) [IsCType S] (src : IntKind) :=
  CVarScope.cons (CPointerType S) (.cons (IntTy src) .nil)
abbrev FunctionRef (scope : List Type) (S : Type) [IsCType S] (src k : IntKind) (w : Nat) :=
  CVarRef (ScopedDraft scope) (CFunctionType (params S src) false (IntTy (bitResultKind k w)))

def ptr (S : Type) [IsCType S] (src : IntKind) :
    CVarRef (ScopedDraft (slots S src)) (CPointerType S) := ⟨0,rfl⟩
def origin (S : Type) [IsCType S] (src : IntKind) : CExpr (ScopedDraft (slots S src)) S :=
  .deref (.var (ptr S src))
def value (S : Type) [IsCType S] (src : IntKind) : CExpr (ScopedDraft (slots S src)) (IntTy src) :=
  .var ⟨1,rfl⟩

/-- The body selects a bit-field of the object reached through parameter
zero. Its declared read type also determines the function result. -/
structure Writer (S : Type) [IsCType S] (src k : IntKind) (w : Nat)
    (source : CExpr (ScopedDraft (slots S src)) (IntTy (bitResultKind k w)))
    (path : List Nat) (u' : Bool) (tag : Nat) (v : Bool) {fs : List Type}
    (ds : MemberEncodings fs) : Prop
    extends DeclaredFrom (origin S src) source path u' tag v ds where
  kind : readKind (root u' tag v ds) source = some (.sliceRead k w)

namespace Writer
variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {S : Type} [IsCType S] {src k : IntKind} {w : Nat}
    {source : CExpr (ScopedDraft (slots S src)) (IntTy (bitResultKind k w))}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {writer : Writer S src k w source path u' tag v ds}
    {fn : FunctionRef scope S src k w} {obj : CVarRef (ScopedDraft scope) S}
    {arg : CVarRef (ScopedDraft scope) (IntTy src)} {raw x : I → Int}

theorem rooted (_a : Writer S src k w source path u' tag v ds) : FieldRoot (origin S src) :=
  .indirect (ptr S src)

def point (a : Writer S src k w source path u' tag v ds) : Int × Int :=
  (FieldLayout.locate (FieldLayout.table (declarations u' tag ds)) (root u' tag v ds) source).get
    (by
      obtain ⟨_,_,_,eq,_⟩ := a.rooted.resolves a.original a.agrees (FieldLayout.table (declarations u' tag ds))
      exact Option.isSome_iff_exists.mpr ⟨_,eq⟩)

theorem point_eq (a : Writer S src k w source path u' tag v ds) :
    FieldLayout.locate (FieldLayout.table (declarations u' tag ds)) (root u' tag v ds)
      source = some a.point := (Option.some_get _).symm

theorem admits (a : Writer S src k w source path u' tag v ds) {c : Int}
    (ok : rawRange (.sliceRead k w) c) : (FieldRead.sliceRead k w).Admits a.point.2 c := by
  obtain ⟨_,_,found,loc,valid⟩ := a.rooted.resolves a.original a.agrees (FieldLayout.table (declarations u' tag ds))
  have kind := a.kind
  rw [readKind,found] at kind
  rw [Option.some.inj (a.point_eq.symm.trans loc)]
  exact valid kind ok

/-- The caller can initialize exactly the carrier selected by the callee. -/
theorem view (a : Writer S src k w source path u' tag v ds) (obj : CVarRef (ScopedDraft scope) S) :
    ∃ e : CExpr (ScopedDraft scope) (IntTy (bitResultKind k w)),
      ∃ access : FieldAccess obj e path u' tag v ds (.sliceRead k w), access.point = a.point := by
  obtain ⟨e,p,ok,same,loc⟩ := a.rooted.localView a.original _ a.agrees obj
  have kind : readKind (root u' tag v ds) e = some (.sliceRead k w) := by
    rw [readKind,same]
    exact a.kind
  let field := accessField u' tag v ds p ok _ kind a.unique a.fits
  exact ⟨e,field,Option.some.inj (field.point_eq.symm.trans ((loc _).trans a.point_eq))⟩

theorem operations (a : Writer S src k w source path u' tag v ds) :
    CExpr.SequenceProof (CExpr.constantLimits (slots S src))
      source (storeRhs (value S src)) source none := by
  have fixed := a.rooted.constant a.original
  exact (CExpr.fixedAssignment (fun n => ⟨(fixed n).1,(fixed n).2.trans (fixed 0).2.symm⟩)
    (fun _ => ⟨rfl,rfl⟩)).seqConstant (CExpr.constantResources fixed)

def time (a : Writer S src k w source path u' tag v ds) := (returnTime a.operations.time).val
def cells (a : Writer S src k w source path u' tag v ds) (n : Nat) :=
  a.operations.cells.val n + (slots S src).length
def charges (a : Writer S src k w source path u' tag v ds) : SourceCosts :=
  SourceCosts.activation a.operations.charges (slots S src).length

theorem activation (a : Writer S src k w source path u' tag v ds) (n : Nat) :
    CExpr.Usage.Fits (fun t m => ∃ p q,
      ((source.assignment (value S src) n).seq (source.usage n)) p q ∧
      t = p + 1 ∧ m = q + (slots S src).length) (a.time n) (a.cells n) := by
  obtain ⟨⟨p,q,run⟩,fits⟩ := a.operations.bounds n
  refine ⟨⟨_,_,p,q,run,rfl,rfl⟩,?_⟩
  rintro _ _ ⟨_,_,used,rfl,rfl⟩
  exact ⟨Nat.add_le_add_right (fits used).1 _,Nat.add_le_add_right (fits used).2 _⟩

def terms (obj : CVarRef (ScopedDraft scope) S) (arg : CVarRef (ScopedDraft scope) (IntTy src))
    (i : Fin (slots S src).length) :
    @CExpr (ScopedDraft scope) _ ((slots S src).get i) ((params S src).witnessAt i) :=
  match i with
  | ⟨0,_⟩ => (.addr obj rfl : CExpr (ScopedDraft scope) (CPointerType S))
  | ⟨1,_⟩ => (.var arg : CExpr (ScopedDraft scope) (IntTy src))

def invoke (a : Writer S src k w source path u' tag v ds) (fn : FunctionRef scope S src k w)
    (obj : CVarRef (ScopedDraft scope) S) (arg : CVarRef (ScopedDraft scope) (IntTy src)) :
    CExpr (ScopedDraft scope) (IntTy (bitResultKind k w)) :=
  .invoke fn (terms obj arg) a.time a.cells

def site (a : Writer S src k w source path u' tag v ds) (fn : FunctionRef scope S src k w) : CallSite :=
  ⟨fn.toNat,CFunctionType (params S src) false (IntTy (bitResultKind k w)),a.time,a.cells⟩

theorem costs (a : Writer S src k w source path u' tag v ds) (fn : FunctionRef scope S src k w)
    (obj : CVarRef (ScopedDraft scope) S) (arg : CVarRef (ScopedDraft scope) (IntTy src)) (n : Nat) :
    exprTimeFn (a.invoke fn obj arg) n = 2 + (exprTimeFn source 0 + 2 + exprTimeFn source 0 + 1) + 1 ∧
      exprMemFn (a.invoke fn obj arg) n = 2 := by
  change 2 + ((source.resource CExpr.work).val n + 2 + (source.resource CExpr.work).val n + 1) + 1 = _ ∧
    max 0 (max 0 (max (max ((source.resource CExpr.scratch).val n) 0)
      ((source.resource CExpr.scratch).val n) + 2)) = 2
  rw [(source.standard n).1,(source.standard n).2,(a.rooted.constant a.original n).1,
    (a.rooted.constant a.original n).2]
  exact ⟨rfl,rfl⟩

structure Prepared (ctx : ScopedDraft scope) (a : Writer S src k w source path u' tag v ds)
    (fn : FunctionRef scope S src k w) (obj : CVarRef (ScopedDraft scope) S)
    (arg : CVarRef (ScopedDraft scope) (IntTy src)) (raw x : I → Int) : Prop where
  domain : Nonempty I
  initialized : ∀ i, rawRange (.sliceRead k w) (raw i)
  range : ∀ i, InRange src (x i)
  resources : CExpr.ResourceProof ctx (a.invoke fn obj arg)
  accounted : ctx.coversCall scope (a.site fn) a.charges

theorem prepare [Nonempty I] (ctx : ScopedDraft scope) (a : Writer S src k w source path u' tag v ds)
    (fn : FunctionRef scope S src k w) (obj : CVarRef (ScopedDraft scope) S)
    (arg : CVarRef (ScopedDraft scope) (IntTy src))
    (init : ∀ i, rawRange (.sliceRead k w) (raw i)) (range : ∀ i, InRange src (x i))
    (resources : CExpr.ResourceProof ctx (a.invoke fn obj arg) := by exact sourceResources)
    (accounted : ctx.coversCall scope (a.site fn) a.charges := by exact sourceCosts) :
    Prepared ctx a fn obj arg raw x := ⟨inferInstance,init,range,resources,accounted⟩

theorem prepareConstant [Nonempty I] (a : Writer S src k w source path u' tag v ds)
    (fn : FunctionRef scope S src k w) (obj : CVarRef (ScopedDraft scope) S)
    (arg : CVarRef (ScopedDraft scope) (IntTy src))
    (init : ∀ i, rawRange (.sliceRead k w) (raw i)) (range : ∀ i, InRange src (x i)) :
    Prepared (CExpr.constantLimits scope) a fn obj arg raw x := by
  refine ⟨inferInstance,init,range,CExpr.fixedResources (fun n => ?_),trivial⟩
  exact ⟨(a.costs fn obj arg n).1.trans (a.costs fn obj arg 0).1.symm,
    (a.costs fn obj arg n).2.trans (a.costs fn obj arg 0).2.symm⟩

theorem Prepared.reload (h : Prepared ctx writer fn obj arg raw x) (i : I) :
    readFieldValue (.sliceRead k w) writer.point.2 (replace writer.point.2 w (raw i) (x i)) =
      some (windowValue k.signed w (x i)) :=
  read (writer.admits (h.initialized i)) _


theorem Prepared.fits_iff (h : Prepared ctx writer fn obj arg raw x) (work cells : Nat) :
    Prepared ((ScopedDraft.empty scope).requiring
      (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)) writer fn obj arg raw x ↔
      2 + (exprTimeFn source 0 + 2 + exprTimeFn source 0 + 1) + 1 ≤ work ∧ 2 ≤ cells := by
  constructor
  · intro use
    have bound := ((ScopedDraft.standardAdmits_iff _ _).mp use.resources.accepted).2 0
    change exprTimeFn _ 0 ≤ work ∧ exprMemFn _ 0 ≤ cells at bound
    rwa [(writer.costs fn obj arg 0).1,(writer.costs fn obj arg 0).2] at bound
  · intro fits
    refine ⟨h.domain,h.initialized,h.range,.derive ((ScopedDraft.standardAdmits_iff _ _).mpr
      ⟨trivial,fun n => ?_⟩),trivial⟩
    change exprTimeFn _ n ≤ work ∧ exprMemFn _ n ≤ cells
    rwa [(writer.costs fn obj arg n).1,(writer.costs fn obj arg n).2]

variable {R : Type} [CResourceType R] [CResource R]

def prices (a : Writer S src k w source path u' tag v ds) (fn : FunctionRef scope S src k w)
    (base : SourceCharges R) : SourceCharges R :=
  {base with invoke := fun slots call =>
    if call.slot = fn.toNat then a.charges base else base.invoke slots call}

theorem priced (a : Writer S src k w source path u' tag v ds) (fn : FunctionRef scope S src k w)
    (base : SourceCharges R) :
    a.charges (a.prices fn base) = (a.prices fn base).invoke scope (a.site fn) := by
  have same : source.resource (CExpr.localCharge (a.prices fn base)) =
      source.resource (CExpr.localCharge base) := a.rooted.reprice a.original base _
  change _ = if fn.toNat = fn.toNat then a.charges base else base.invoke scope (a.site fn)
  rw [ite_eq_left rfl]
  simp only [charges,SourceCosts.activation,CExpr.SequenceProof.charges,SourceCosts.seq,
    CExpr.operationCharges,CExpr.operationCost,storeRhs,same]
  rfl

theorem Prepared.limiting_iff (h : Prepared ctx writer fn obj arg raw x)
    (base : SourceCharges R) (law : SourceLaw R) (limit : R) :
    Prepared (ctx.limiting (writer.prices fn base) law limit) writer fn obj arg raw x ↔
      law.covers ((writer.invoke fn obj arg).operationCharges none (writer.prices fn base)) limit := by
  refine ⟨fun use => use.resources.additional.2,fun fits =>
    ⟨h.domain,h.initialized,h.range,.derive h.resources.accepted ⟨h.resources.additional,fits⟩,
      h.accounted,?_⟩⟩
  rw [← writer.priced fn base]
  exact law.refl _

namespace Prepared
variable {view : CExpr (ScopedDraft scope) (IntTy (bitResultKind k w))}
    {field : FieldAccess obj view path u' tag v ds (.sliceRead k w)}
    {β : Type} [IsCType β] {next : CExpr (ScopedDraft scope) β} {steps : List Nat}
    {j : IntKind} {n : Nat} {other : FieldAccess obj next steps u' tag v ds (.sliceRead j n)}
    {current observed : I → Int}
variable {h : Prepared ctx writer fn obj arg raw x}

/-- The first view describes the writer's carrier in the caller. The
following expression has its own declared path into that same object. -/
structure ThenRead (_h : Prepared ctx writer fn obj arg raw x)
    (field : FieldAccess obj view path u' tag v ds (.sliceRead k w))
    (other : FieldAccess obj next steps u' tag v ds (.sliceRead j n))
    (current observed : I → Int) : Prop where
  position : field.point = writer.point
  carrier : field.CarrierAfter other (field.updated raw x) current
  read : other.PreparedRead ctx current observed
  both : CExpr.SequenceProof ctx (writer.invoke fn obj arg) none next none

theorem thenRead (h : Prepared ctx writer fn obj arg raw x)
    (use : field.CarrierAfter other (field.updated raw x) current)
    (position : field.point = writer.point := by rfl)
    (both : CExpr.SequenceProof ctx (writer.invoke fn obj arg) none next none :=
      by exact h.resources.seq sourceResources) :
    h.ThenRead field other current (fun i => other.result _ (use.ranges h.initialized i)) :=
  ⟨position,use,use.read h.domain h.initialized both.second,both⟩

theorem thenReadConstant (h : Prepared (CExpr.constantLimits scope) writer fn obj arg raw x)
    (use : field.CarrierAfter other (field.updated raw x) current)
    (position : field.point = writer.point := by rfl) :
    h.ThenRead field other current (fun i => other.result _ (use.ranges h.initialized i)) :=
  h.thenRead use position (h.resources.seqConstant (CExpr.constantResources other.constant))

namespace ThenRead
variable (use : h.ThenRead field other current observed)

theorem observed_eq (use : h.ThenRead field other current observed) (i : I) :
    observed i = other.result _ (use.carrier.ranges h.initialized i) :=
  Option.some.inj ((use.read.read i).symm.trans (other.result_eq _ _))

theorem costs (use : h.ThenRead field other current observed) (m : Nat) :
    use.both.time.val m = exprTimeFn (writer.invoke fn obj arg) 0 + exprTimeFn next 0 ∧
      use.both.cells.val m = 2 := by
  let a := writer.invoke fn obj arg
  change (a.resource CExpr.work).val m + (next.resource CExpr.work).val m = _ ∧
    max ((a.resource CExpr.scratch).val m) ((next.resource CExpr.scratch).val m) = 2
  rw [(a.standard m).1,(a.standard m).2,(next.standard m).1,(next.standard m).2,
    (other.constant m).1,(other.constant m).2]
  exact ⟨congrArg (· + _) ((writer.costs fn obj arg m).1.trans (writer.costs fn obj arg 0).1.symm),
    by rw [(writer.costs fn obj arg m).2,Nat.max_zero]⟩

include use in
theorem fits_iff (work cells : Nat) :
    (∃ prev : Prepared (ctx.requiring (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells))
      writer fn obj arg raw x, prev.ThenRead field other current observed) ↔
      exprTimeFn (writer.invoke fn obj arg) 0 + exprTimeFn next 0 ≤ work ∧ 2 ≤ cells := by
  have caps := use.both.fits_iff work cells
  constructor
  · rintro ⟨_,ok⟩
    have bound := caps.mp ok.both 0
    rwa [(use.costs 0).1,(use.costs 0).2] at bound
  · intro fits
    have both := caps.mpr (fun m => by rwa [(use.costs m).1,(use.costs m).2])
    exact ⟨⟨h.domain,h.initialized,h.range,both.first,h.accounted⟩,
      use.position,use.carrier,⟨h.domain,use.read.read,both.second⟩,both⟩

theorem limiting_iff (use : h.ThenRead field other current observed)
    (base : SourceCharges R) (law : SourceLaw R) (limit : R) :
    let prices := writer.prices fn base
    (∃ prev : Prepared (ctx.limiting prices law limit) writer fn obj arg raw x,
      prev.ThenRead field other current observed) ↔
      law.covers ((writer.invoke fn obj arg).operationCharges none prices) limit ∧
      law.covers (next.operationCharges none prices) limit ∧ law.covers (use.both.charges prices) limit := by
  intro prices
  have paid := use.both.limiting_iff prices law limit
  refine ⟨fun ⟨_,ok⟩ => paid.mp ok.both,fun fits => ?_⟩
  have both := paid.mpr fits
  exact ⟨(h.limiting_iff base law limit).mpr fits.1,use.position,use.carrier,
    ⟨h.domain,use.read.read,both.second⟩,both⟩

end ThenRead
end Prepared

end Writer
end LeanC.Native.Aggregate.Packed
