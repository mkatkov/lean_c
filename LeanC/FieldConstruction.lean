import LeanC.FieldLayout
import LeanC.ScalarConstruction

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel
variable {scope : List Type} {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef (ScopedDraft scope) S} {source : CExpr (ScopedDraft scope) α}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {r : FieldRead} {ctx : ScopedDraft scope} {I : Type u} {raw value : I → Int}

def readKind (first : Selection) (e : CExpr (ScopedDraft scope) α) : Option FieldRead :=
  match inspect first e with
  | some s => readable s
  | none => none

/-- All inputs come from the declaration and original expression.
In particular, the root size is computed by LeanC. -/
structure DeclaredFrom (origin : CExpr (ScopedDraft scope) S)
    (source : CExpr (ScopedDraft scope) α) (path : List Nat)
    (u' : Bool) (tag : Nat) (v : Bool) (ds : MemberEncodings fs) : Prop where
  original : SelectionFrom origin source path
  agrees : Agrees (root u' tag v ds) source
  unique : UniqueTags (declarations u' tag ds)
  fits : (FieldLayout.table (declarations u' tag ds) tag).1 ≤ 18446744073709551615

structure DeclaredPath (base : CVarRef (ScopedDraft scope) S)
    (source : CExpr (ScopedDraft scope) α) (path : List Nat)
    (u' : Bool) (tag : Nat) (v : Bool) (ds : MemberEncodings fs) : Prop
    extends DeclaredFrom (.var base) source path u' tag v ds

variable {origin : CExpr (ScopedDraft scope) S}

theorem FieldRoot.constant (rooted : FieldRoot origin) (p : SelectionFrom origin source path) (n : Nat) :
    exprTimeFn source n = exprTimeFn source 0 ∧ exprMemFn source n = 0 := by
  induction p with
  | here => cases rooted <;> exact ⟨rfl,rfl⟩
  | field _ _ _ ih => exact ⟨congrArg Nat.succ ih.1, ih.2⟩

theorem FieldRoot.reprice {R : Type} [CResourceType R] [CResource R]
    (rooted : FieldRoot origin) (p : SelectionFrom origin source path)
    (base : SourceCharges R) (calls : List Type → CallSite → R) :
    source.resource (CExpr.localCharge {base with invoke := calls}) =
      source.resource (CExpr.localCharge base) := by
  induction p with
  | here => cases rooted <;> rfl
  | field _ _ _ ih => simp only [CExpr.resource,ih]; rfl

theorem DeclaredPath.constant (h : DeclaredPath base source path u' tag v ds) (n : Nat) :
    exprTimeFn source n = exprTimeFn source 0 ∧ exprMemFn source n = 0 :=
  (FieldRoot.direct base).constant h.original n

private theorem placed {t : FieldLayout.Table} {m : ObjectModel.NativeMember} {x : Int}
    (kind : fieldReadOf m = some r) (range : rawRange r x) (pos : Int) :
    r.Admits (FieldLayout.place t pos m).2 x := by
  cases m with
  | compositeField | arrayField => cases kind
  | scalarField p =>
    obtain ⟨k,v⟩ := p
    cases v <;> cases kind
    cases k <;> exact ⟨rfl,range⟩
  | bitField k w v p =>
    cases v <;> cases p <;> try cases kind
    rw [fieldReadOf] at kind
    split at kind
    · rename_i good
      cases kind
      change (bitCarrierOK k && (decide ((w : Int) ≤ width k) && (false || decide (0 < (w : Int))))) = true at good
      simp only [Bool.false_or,Bool.and_eq_true,decide_eq_true_eq] at good
      have carrier : width k ≤ 32 := by
        have := good.1
        cases k <;> first | decide | contradiction
      have positive : 0 < width k := by cases k <;> decide
      have aligned : FieldLayout.boundary k pos ≤ pos := by
        have remainder := Int.emod_nonneg pos (Int.ne_of_gt positive)
        rw [Int.emod_def,Int.mul_comm] at remainder
        unfold FieldLayout.boundary
        omega
      refine ⟨carrier,by omega,?_,?_,range⟩
      all_goals simp only [FieldLayout.place]; split <;> simp only <;> omega
    · cases kind

private theorem step_admits {parent s : Selection} {i : Nat} {x : Int}
    (chosen : child parent i = some s) (kind : readable s = some r) (range : rawRange r x)
    (t : FieldLayout.Table) : r.Admits (FieldLayout.step t parent i s).2 x := by
  unfold readable at kind
  split at kind <;> try contradiction
  obtain ⟨v,_,m⟩ := parent
  cases m with
  | scalar | array | bits => cases chosen
  | composite => exact placed kind range _

/-- The source cursor always reaches the selected carrier, including
a bit slice that must move to a fresh storage unit. -/
theorem FieldRoot.resolves (rooted : FieldRoot origin) (p : SelectionFrom origin source path)
    (agree : Agrees (root u' tag v ds) source)
    (t : FieldLayout.Table) :
    let first := root u' tag v ds
    ∃ s xy, inspect first source = some s ∧ FieldLayout.locate t first source = some xy ∧
      ∀ {r x}, readable s = some r → rawRange r x → r.Admits xy.2 x := by
  induction p with
  | here => cases rooted <;> exact ⟨_,_,rfl,rfl,fun {_ _} kind => by cases kind⟩
  | field prior i member ih =>
    obtain ⟨prev,s,childAt,_⟩ := agree
    obtain ⟨parent,⟨off,bit⟩,found,xy,_⟩ := ih prev
    rw [found,Option.bind_some] at childAt
    refine ⟨s, (off + (FieldLayout.step t parent i s).1,(FieldLayout.step t parent i s).2),
      ?_,?_,fun kind range => step_admits childAt kind range t⟩
    · simp [inspect,found,childAt]
    · simp [FieldLayout.locate,xy,found,childAt]

theorem DeclaredPath.resolves (h : DeclaredPath base source path u' tag v ds)
    (t : FieldLayout.Table) :
    let first := root u' tag v ds
    ∃ s xy, inspect first source = some s ∧ FieldLayout.locate t first source = some xy ∧
      ∀ {r x}, readable s = some r → rawRange r x → r.Admits xy.2 x :=
  (FieldRoot.direct base).resolves h.original h.agrees t

/-- Recover the corresponding local view solely for reasoning about
the caller's bytes. The actual callee expression is unchanged. -/
theorem FieldRoot.localView {caller : List Type} (rooted : FieldRoot origin)
    (p : SelectionFrom origin source path) (first : Selection)
    (agree : Agrees first source) (obj : CVarRef (ScopedDraft caller) S) :
    ∃ view : CExpr (ScopedDraft caller) α, LocalSelection obj view path ∧ Agrees first view ∧
      inspect first view = inspect first source ∧
      ∀ t, FieldLayout.locate t first view = FieldLayout.locate t first source := by
  induction p with
  | here =>
    cases rooted with
    | direct => exact ⟨.var obj,.here,agree,rfl,fun _ => rfl⟩
    | indirect => exact ⟨.var obj,.here,agree.2,rfl,fun _ => rfl⟩
  | field prior i member ih =>
    obtain ⟨view,chain,ok,same,loc⟩ := ih agree.1
    refine ⟨.field view i member,.field chain i member,⟨ok,?_⟩,?_,?_⟩
    · rw [same]
      exact agree.2
    · simp only [inspect,same]
    · intro t
      simp only [FieldLayout.locate,loc,same]

structure FieldAccess (base : CVarRef (ScopedDraft scope) S)
    (source : CExpr (ScopedDraft scope) α) (path : List Nat)
    (u' : Bool) (tag : Nat) (v : Bool) (ds : MemberEncodings fs) (r : FieldRead) : Prop
    extends DeclaredPath base source path u' tag v ds where
  kind : readKind (root u' tag v ds) source = some r

theorem accessField (u' : Bool) (tag : Nat) (v : Bool) (ds : MemberEncodings fs)
    (p : LocalSelection base source path) (ok : Agrees (root u' tag v ds) source)
    (r : FieldRead) (kind : readKind (root u' tag v ds) source = some r := by rfl)
    (unique : UniqueTags (declarations u' tag ds) := by decide)
    (fits : (FieldLayout.table (declarations u' tag ds) tag).1 ≤ 18446744073709551615 := by decide) :
    FieldAccess base source path u' tag v ds r := ⟨⟨p,ok,unique,fits⟩,kind⟩

namespace FieldAccess

def observe (_h : FieldAccess base source path u' tag v ds r) (x : Int) :=
  (FieldLayout.locate (FieldLayout.table (declarations u' tag ds)) (root u' tag v ds) source).bind
    fun xy => readFieldValue r xy.2 x

/-- Exact definedness criterion for the source read, with no target
offset, carrier proof or result supplied by the author. -/
theorem domain (a : FieldAccess base source path u' tag v ds r) (x : Int) :
    (∃ z, a.observe x = some z) ↔ rawRange r x := by
  obtain ⟨s,xy,found,whereAt,valid⟩ := a.resolves (FieldLayout.table (declarations u' tag ds))
  have kind := a.kind
  rw [readKind,found] at kind
  simp only [observe,whereAt,Option.bind_some]
  exact ⟨fun ⟨_,h⟩ => (field_ranges h).1,
    fun range => (readFieldValue_domain _ _ _).mpr (valid kind range)⟩

def result (a : FieldAccess base source path u' tag v ds r) (x : Int) (ok : rawRange r x) : Int :=
  (a.observe x).get (Option.isSome_iff_exists.mpr ((a.domain x).mpr ok))

theorem result_eq (a : FieldAccess base source path u' tag v ds r) (x : Int) (ok : rawRange r x) :
    a.observe x = some (a.result x ok) := (Option.some_get _).symm

structure PreparedRead (ctx : ScopedDraft scope) (h : FieldAccess base source path u' tag v ds r)
    (raw value : I → Int) : Prop where
  domain : Nonempty I
  read : ∀ i, h.observe (raw i) = some (value i)
  resources : CExpr.ResourceProof ctx source

variable {access : FieldAccess base source path u' tag v ds r}

theorem PreparedRead.ranges (h : access.PreparedRead ctx raw value) (i : I) :
    rawRange r (raw i) ∧ scalarRange (resultOfRead r) (value i) := by
  have ok := h.read i
  unfold observe at ok
  obtain ⟨xy,_,read⟩ := Option.bind_eq_some_iff.mp ok
  exact field_ranges read

theorem prepareRead [Nonempty I] (access : FieldAccess base source path u' tag v ds r)
    (ctx : ScopedDraft scope) (raw value : I → Int)
    (read : ∀ i, access.observe (raw i) = some (value i))
    (resources : CExpr.ResourceProof ctx source := by exact sourceResources) :
    access.PreparedRead ctx raw value := ⟨inferInstance,read,resources⟩

theorem prepareReadConstant [Nonempty I] (access : FieldAccess base source path u' tag v ds r)
    (raw value : I → Int) (read : ∀ i, access.observe (raw i) = some (value i)) :
    access.PreparedRead (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) raw value :=
  ⟨inferInstance,read,CExpr.constantResources access.constant⟩

/-- Use the computed observation as the specification when the client
only supplies the initial carrier. -/
theorem prepareCarrier [Nonempty I] (a : FieldAccess base source path u' tag v ds r)
    (ctx : ScopedDraft scope) (raw : I → Int) (ok : ∀ i, rawRange r (raw i))
    (resources : CExpr.ResourceProof ctx source := by exact sourceResources) :
    a.PreparedRead ctx raw (fun i => a.result (raw i) (ok i)) :=
  a.prepareRead ctx raw _ (fun i => a.result_eq _ (ok i)) resources

theorem prepareCarrierConstant [Nonempty I] (a : FieldAccess base source path u' tag v ds r)
    (raw : I → Int) (ok : ∀ i, rawRange r (raw i)) :
    a.PreparedRead (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) raw (fun i => a.result (raw i) (ok i)) :=
  a.prepareReadConstant raw _ (fun i => a.result_eq _ (ok i))

variable {k : IntKind} {w : Nat} {d : IntegerDecl} {env : I → IntegerBindings}
    {rhs : CheckedInteger (ScopedDraft scope) env d value}

structure PreparedUpdate (ctx : ScopedDraft scope)
    (_access : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (raw : I → Int) (rhs : CheckedInteger (ScopedDraft scope) env d value) : Prop where
  domain : Nonempty I
  initialized : ∀ i, rawRange (.sliceRead k w) (raw i)
  resources : CExpr.ResourceProof ctx source (storeRhs rhs.term.expr)

theorem prepareUpdate [Nonempty I] (access : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (ctx : ScopedDraft scope) (raw : I → Int) (init : ∀ i, rawRange (.sliceRead k w) (raw i))
    (rhs : CheckedInteger (ScopedDraft scope) env d value)
    (resources : CExpr.ResourceProof ctx source (storeRhs rhs.term.expr) := by exact sourceResources) :
    access.PreparedUpdate ctx raw rhs := ⟨inferInstance,init,resources⟩

theorem prepareUpdateConstant [Nonempty I]
    (access : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (raw : I → Int) (init : ∀ i, rawRange (.sliceRead k w) (raw i))
    (rhs : CheckedInteger (ScopedDraft scope) env d value) :
    access.PreparedUpdate (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) raw rhs :=
  ⟨inferInstance,init,CExpr.constantAssignment access.constant rhs.term.scalarCost⟩

/-- A named bit-field has a positive width within its declared carrier.
Use that width, even when the result has a different signedness. -/
theorem width_ok (h : FieldAccess base source path u' tag v ds (.sliceRead k w)) :
    0 < w ∧ (w : Int) ≤ width k := by
  obtain ⟨s,xy,found,_,valid⟩ := h.resolves (FieldLayout.table (declarations u' tag ds))
  have kind := h.kind
  rw [readKind,found] at kind
  have zero : rawRange (.sliceRead k w) 0 := by
    change 0 ≤ (0 : Int) ∧ 0 < span k
    cases k <;> decide
  obtain ⟨_,pos,lo,hi,_⟩ := valid kind zero
  omega

theorem PreparedUpdate.result {h : FieldAccess base source path u' tag v ds (.sliceRead k w)}
    (_p : h.PreparedUpdate ctx raw rhs) (i : I) :
    InRange (bitResultKind k w) (windowValue k.signed w (value i)) :=
  slice_range k w (value i) h.width_ok

end FieldAccess
end LeanC.Native.Aggregate
