import LeanC.Library
import LeanC.Native.StaticConstruction

/-!
A client of a libc declaration can already type a call, recover its
library slot and charge its arguments. Which such declarations can an
executable program actually supply?
-/

namespace LeanC.Tests.LibcLink
open Clight

variable {host lib : CProgram.{u}} {slot : Nat} {f : CFunc.{u}}

/-- Search returns a pointer to the input or null. Other currently
admitted bodies retain a scalar result. -/
def supportedResult (f : CFunc) : Prop :=
  (∃ ctx, ∃ ready : Traversal.search.Ready ctx, f = .withTraversal .search ready) ∨
    ∃ (ps : CVarScope f.parameters) (d : ScalarDecl),
      f.signature = CFunctionType ps false d.type

theorem resultOfExecutable (h : f.Executable) : supportedResult f := by
  cases h with
  | @traversal op ctx ready =>
    cases op with
    | search => exact .inl ⟨ctx,ready,rfl⟩
    | compare => exact .inr ⟨Traversal.compare.params,.integer (.fixed .s32),rfl⟩
  | @defined _ _ _ ps _ _ b =>
    refine .inr ⟨ps,b.decl,?_⟩
    cases b with
    | @integer _ _ sz sg => cases sz <;> cases sg <;> rfl
    | floating | scalar => rfl
  | @parameters ds _ _ d => exact .inr ⟨ScalarDecl.parameters ds,d,rfl⟩
  | @caller _ _ _ b _ _ _ _ path =>
    exact .inr ⟨.nil,b.decl,path.signature⟩
  | @computed _ _ _ d => exact .inr ⟨.nil,d,rfl⟩
  | steps => exact .inr ⟨.nil,.integer (.fixed .s32),rfl⟩

/-- The library position is relative to its own function list. The host
can import exactly the original signature and both charges at the shifted
slot. No assumption about either program's entry point is needed here. -/
theorem resolves_iff (host lib : CProgram.{u}) (slot : Nat) (sig : Type)
    (time memory : Nat → Nat) :
    callResolves (host.appendLibrary lib) ((programFuncs host).length + slot) sig time memory ↔
      callResolves lib slot sig time memory := by
  unfold callResolves
  rw [CProgram.library_lookup]

/-- A checked combined program must implement each imported declaration
with the original definition and one of the supported results. -/
theorem checkedExport (checked : ProgramMeetsSpec (host.appendLibrary lib))
    (found : programFindFunc lib slot = some f) :
    f.Executable ∧ supportedResult f := by
  have executable := checked.definition ((host.library_lookup lib slot).trans found)
  exact ⟨executable,resultOfExecutable executable⟩

section Invocation

variable {α : Type} [IsCType α] {ts : List Type} {ps : CVarScope ts}
  {Γ : Type v} [CContext Γ]

/-- The typed reference in the client's scope must use the absolute
position. All nested argument calls must still resolve independently. -/
theorem invocation_iff
    (found : programFindFunc lib slot = some f)
    (ref : CVarRef Γ (CFunctionType ps false α))
    (atSlot : ref.toNat = (programFuncs host).length + slot)
    (sig : f.signature = CFunctionType ps false α)
    (args : (i : Fin ts.length) → @CExpr Γ _ (ts.get i) (ps.witnessAt i)) :
    (∀ s ∈ exprCalls (f.invoke ref sig args),
      callResolves (host.appendLibrary lib) s.slot s.signature s.declaredTime s.declaredMem) ↔
    (∀ i, ∀ s ∈ @exprCalls Γ _ (ts.get i) (ps.witnessAt i) (args i),
      callResolves (host.appendLibrary lib) s.slot s.signature s.declaredTime s.declaredMem) := by
  simp only [CFunc.invoke,exprCalls,List.mem_cons,List.mem_flatten,List.mem_ofFn]
  constructor
  · exact fun h i s used => h s (.inr ⟨_,⟨i,rfl⟩,used⟩)
  · rintro h s (rfl | ⟨_,⟨i,rfl⟩,used⟩)
    · rw [atSlot,resolves_iff]
      exact ⟨f,found,sig,rfl,rfl⟩
    · exact h i s used

end Invocation

/-- Place the client's locals after the global registry so local bindings
do not move a library export. -/
def localRef {p : CProgram.{u}} {σ : Type} [IsPointedCType σ] {time memory}
    (ok : callResolves p slot σ time memory) (locals : List Type) :
    CVarRef (ScopedDraft ((programFuncs p).map CFunc.signature ++ locals)) σ := by
  refine ⟨slot,?_⟩
  have declared : ((programFuncs p).map CFunc.signature)[slot]? = some σ := ok.ref.declared
  change ((programFuncs p).map CFunc.signature ++ locals)[slot]? = some σ
  rw [List.getElem?_append_left (List.getElem?_eq_some_iff.mp declared).choose,declared]

/-- A local actual for each parameter. The program determines the
number of preceding global slots, regardless of the prototype. -/
def localArg (p : CProgram.{u}) {ts : List Type} (ps : CVarScope ts) (i : Fin ts.length) :
    @CExpr (ScopedDraft ((programFuncs p).map CFunc.signature ++ ts)) _
      (ts.get i) (ps.witnessAt i) := by
  letI := ps.witnessAt i
  let globals := (programFuncs p).map CFunc.signature
  refine .var ⟨globals.length + i.val,?_⟩
  change (globals ++ ts)[globals.length + i.val]? = some (ts.get i)
  rw [List.getElem?_append_right (Nat.le_add_right _ _), Nat.add_sub_cancel_left,
    List.getElem?_eq_getElem i.isLt]
  rfl

namespace Memchr

abbrev VoidPtr := CPointerType CVoidType
abbrev ConstVoidPtr := CPointerType (CTypeQualificationConst CVoidType)

/-- The public prototype uses a qualified pointee and an unqualified
result pointer, with the x86-64 Linux widths for int and size_t. -/
abbrev formals := [ConstVoidPtr,CInt32Type,CUInt64Type]
def params : CVarScope formals :=
  .cons ConstVoidPtr (.cons CInt32Type (.cons CUInt64Type .nil))

variable (time memory : Nat → Nat)

def declaration : CFunc.{0} := .leaf (params := params) (α := VoidPtr) .mk time memory

def library : CProgram.{0} :=
  { mods := [⟨[declaration time memory],[]⟩], main := 0, pool := [] }

variable (client : CProgram.{0})

theorem imported :
    callResolves (client.appendLibrary (library time memory)) ((programFuncs client).length + 0)
      (CFunctionType params false VoidPtr) time memory :=
  (resolves_iff _ _ _ _ _ _).mpr ⟨declaration time memory,rfl,funcMatchesCall_refl _⟩

abbrev Caller := ScopedDraft
  (((programFuncs (client.appendLibrary (library time memory))).map CFunc.signature) ++ formals)

def args (i : Fin formals.length) :
    @CExpr (Caller time memory client) _ (formals.get i) (params.witnessAt i) :=
  localArg (client.appendLibrary (library time memory)) params i

def call : CExpr (Caller time memory client) VoidPtr :=
  (declaration time memory).invoke (localRef (imported time memory client) formals)
    rfl (args time memory client)

-- The first argument retains its pointee qualifier through scope lookup.
-- A separate conversion rule would be needed to change the pointer type.
example : CExpr (Caller time memory client) ConstVoidPtr := by
  fail_if_success have _ : CExpr (Caller time memory client) VoidPtr := args time memory client 0
  exact args time memory client 0

/-- Three actual arguments are read, then dispatch incurs one unit.
The callee's bounds remain assumptions. -/
theorem charges (n : Nat) : exprTimeBound (call time memory client) n = 3 + time n + 1 ∧
    exprMemBound (call time memory client) n = memory n := by
  constructor
  · rfl
  · change Nat.max 0 (Nat.max 0 (Nat.max 0 (memory n))) = memory n
    simp

theorem resolved : ∀ s ∈ exprCalls (call time memory client),
    callResolves (client.appendLibrary (library time memory)) s.slot s.signature s.declaredTime s.declaredMem := by
  apply (invocation_iff (lib := library time memory) (slot := 0) rfl _ rfl _ _).mpr
  intro i s used
  cases used

/-- A typed, priced, resolved call still cannot make an external assumption
into a verified libc module, regardless of the client or assumed bounds. -/
theorem noExecutable : ¬ ProgramMeetsSpec (client.appendLibrary (library time memory)) := by
  intro checked
  have executable := (checkedExport (slot := 0) (f := declaration time memory) checked rfl).1
  cases executable

end Memchr

section Native
open Native CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight

open CompCert4Lean.Common.AST (cc_default)

private theorem parameterSignature (h : f.ReturnsScalar) (ps : f.ParameterBody) :
    ∃ (ds : List ScalarDecl) (d : ScalarDecl), type_of_fundef (.Internal h.function) =
      .Tfunction (ds.map scalarExprType) (scalarExprType d) cc_default := by
  obtain ⟨ks,_,_,d,_,_,b,ready,rfl⟩ := ps
  refine ⟨ks.map IntegerCall.fixedDecl,d,?_⟩
  rw [CFunc.ReturnsScalar.scalar_eq b ready,List.map_map]
  exact IntegerCall.delivered_signature b ready

private theorem loweredSignature (h : f.ReturnsScalar) :
    ∃ (ds : List ScalarDecl) (d : ScalarDecl), type_of_fundef (.Internal h.function) =
      .Tfunction (ds.map scalarExprType) (scalarExprType d) cc_default := by
  cases f with
  | @withBody _ _ ts _ _ _ body =>
    cases ts with
    | nil => exact ⟨[],body.decl,body.closedSignature⟩
    | cons => exact parameterSignature h h
  | @withParameters ds _ _ d _ _ b ready =>
    exact ⟨ds,d,(IntegerCall.deliverParameters b ready).property.signature⟩
  | withCall b path => exact ⟨[],b.decl,path.fnSignature⟩
  | @withComputed _ _ _ d _ _ _ ready => exact ⟨[],d,ready.signature⟩
  | _ => contradiction

/-- The obstruction is observable in the delivered Clight program.
Neither the result nor any formal can have pointer type in the scalar
registry. This also excludes routines returning integers over buffers. -/
theorem noPointers {p : CProgram.{u}} (h : p.ScalarRegistry) {id} {fn : function}
    (used : (id,.Gfun (.Internal fn)) ∈ (Static.image h.linked).prog_defs)
    (target : Ctypes.type) (attr : Ctypes.attr) :
    fn.fn_return ≠ .Tpointer target attr ∧
    .Tpointer target attr ∉ Ctypes.type_of_params fn.fn_params := by
  change (id,.Gfun (.Internal fn)) ∈ h.definitions at used
  obtain ⟨j,eq⟩ := List.mem_ofFn.mp used
  cases eq
  obtain ⟨ds,d,sig⟩ := loweredSignature (h.bodies _ (List.get_mem (programFuncs p) j))
  have scalar (a : ScalarDecl) : scalarExprType a ≠ .Tpointer target attr := by
    cases a with
    | integer k => rw [scalarExprType]; cases k.kind <;> intro e <;> contradiction
    | floating fmt => cases fmt <;> intro e <;> contradiction
  unfold type_of_fundef type_of_function at sig
  injection sig with args ret
  rw [args,ret]
  refine ⟨scalar d,fun member => ?_⟩
  obtain ⟨a,_,same⟩ := List.mem_map.mp member
  exact scalar a same

end Native
end LeanC.Tests.LibcLink
