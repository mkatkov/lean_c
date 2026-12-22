import LeanC.Contract.SizedCall
import Tests.TestLibcRegistry
import Tests.TestLibcMemcmp
import LeanC.Native.IntegerPair

/-!
Can one client select the right executable definition and price at
each of two pointer-taking declarations? Reuse appendLibrary, poolId
and pairImage. Both slots now store admitted source bodies.
-/
namespace Tests.LibcRegister

open LeanC LeanC.BoundedScan LeanC.Tests.LibcLink LeanC.LibcLimits
open Examples.CopyIndex (countLaw)

abbrev compareFormals := Traversal.compare.formals
abbrev compareParams := Traversal.compare.params

def compareWork := Traversal.compare.work.val
def compareCells := Traversal.compare.cells.val

def compareDecl : CFunc.{0} := .withTraversal .compare LibcDifference.ready
def searchDecl : CFunc.{0} := .withTraversal .search LibcFunction.ready
def compareLib : CProgram.{0} := { mods := [⟨[compareDecl],[]⟩], main := 0, pool := [] }
def searchLib : CProgram.{0} := { mods := [⟨[searchDecl],[]⟩], main := 0, pool := [] }
def declarations := compareLib.appendLibrary searchLib

theorem compareFound : programFindFunc declarations 0 = some compareDecl :=
  CProgram.host_lookup searchLib (p := compareLib) rfl

theorem searchFound : programFindFunc declarations 1 = some searchDecl :=
  (compareLib.library_lookup searchLib 0).trans rfl

theorem registered : ProgramMeetsSpec declarations := by
  refine mkProgramMeetsSpec _ ⟨_,compareFound⟩ ?_ ?_ ?_
  · intro f h
    change f ∈ [compareDecl,searchDecl] at h
    simp only [List.mem_cons,List.not_mem_nil,or_false] at h
    rcases h with rfl | rfl <;> exact .traversal
  · intro _ h; cases h
  · intro _ h; cases h

abbrev compareScope := (programFuncs declarations).map CFunc.signature ++ compareFormals

def compareArg (i : Fin compareFormals.length) :
    @CExpr (ScopedDraft compareScope) _ (compareFormals.get i) (compareParams.witnessAt i) :=
  localArg declarations compareParams i

theorem compareResolved : callResolves declarations 0
    (CFunctionType compareParams false CInt32Type) compareWork compareCells :=
  ⟨_,compareFound,funcMatchesCall_refl _⟩

def compareCall :=
  compareDecl.invoke (localRef compareResolved compareFormals) rfl compareArg

abbrev searchCall := LibcRegistry.source compareLib

def compareSite : CallSite := ⟨0,compareDecl.signature,compareWork,compareCells⟩
abbrev searchSite := LibcRegistry.site compareLib

theorem selections :
    exprCalls compareCall = [compareSite] ∧ exprCalls searchCall = [searchSite] ∧
    compareSite.slot ≠ searchSite.slot := ⟨rfl,rfl,by decide⟩

/-- Price both imports from their source expressions. For each use
n will be constrained by the last saved argument of the call. -/
def limits {slots : List Type} {α : Type} [IsCType α] (scope : List Type)
    (site : CallSite) (probe : CExpr (ScopedDraft slots) α) (n t s cap : Nat) :=
  ((ScopedDraft.empty scope).requiring (fun w m => w.val n ≤ t ∧ m.val n ≤ s)).limiting
    (SizedCall.quote site.slot (SizedCall.activation probe 3) id n loads) countLaw ⟨cap⟩

def searchBudget (n : Nat) :=
  limits (LibcRegistry.callerScope compareLib) searchSite LibcMemchr.probeExpr n (8+10*n) 4 (n+1)

def compareBudget (n : Nat) :=
  limits compareScope compareSite LibcLimits.difference n (8+12*n) 5 (n*2+1)

theorem searchPaid (n : Nat) :
    CExpr.ResourceProof (searchBudget n) searchCall ∧
    (searchBudget n).coversCall (LibcRegistry.callerScope compareLib) searchSite (SizedCall.activation LibcMemchr.probeExpr 3 n) := by
  have paid := LibcRegistry.caller_paid compareLib n
  unfold searchBudget
  rw [Nat.mul_comm 10 n]
  exact paid

theorem comparePaid (n : Nat) :
    CExpr.ResourceProof (compareBudget n) compareCall ∧
    (compareBudget n).coversCall compareScope compareSite (SizedCall.activation LibcLimits.difference 3 n) := by
  have price := SizedCall.quote_same compareSite
    (SizedCall.activation LibcLimits.difference 3) id n loads compareScope
  refine ⟨.derive ?_ ⟨trivial,?_⟩,?_⟩
  · rw [ScopedDraft.standardAdmits_iff]
    change True ∧ 3 + ((scanWork LibcLimits.difference).val n + 1) + 1 ≤ 8 + 12*n ∧
      Nat.max 0 (Nat.max 0 (Nat.max 0 ((scanCells LibcLimits.difference).val n + 1 + 3))) ≤ 5
    simp only [LibcDifference.costs,Nat.zero_max]
    exact ⟨trivial,by omega,by decide⟩
  · change 0 + (0 + (0 + (((SizedCall.quote compareSite.slot
      (SizedCall.activation LibcLimits.difference 3) id n loads).invoke compareScope compareSite).val + 1))) ≤ _
    rw [price]
    change 0 + (0 + (0 + ((charges LibcLimits.difference n loads).val + 0 + 1))) ≤ n * 2 + 1
    simp [two_buffers]
  · exact SizedCall.covers_activation (e := LibcLimits.difference) (arity := 3)
      rfl id n loads countLaw ⟨n*2+1⟩ (by trivial)

open LeanC.Native LeanC.Native.Resource LeanC.Native.Parameters LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Heap
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {sc : Nat → ScopedDraft LibcMemchr.slots} {cc : Nat → ScopedDraft pairSlots}
    (s : LibcFunction.Ready sc) (c : LibcDifference.Ready cc)

abbrev key (site : CallSite) := Static.poolId 0 site.slot

/-- Both source activations are admitted at every size before linking.
pairImage lists the second function first. Its chosen main field does
not provide a hosted entry point. Neither body refers to globals. -/
def linked (s : LibcFunction.Ready sc) (c : LibcDifference.Ready cc) :=
  IntegerCall.pairImage (key searchSite) (key compareSite)
    (LibcFunction.definition s) (LibcMemcmp.definition c) Pointer.callLayouts

theorem covered : LibcMemcmp.Covered (linked s c) := by
  obtain ⟨initial,init⟩ := IntegerCall.pair_initialized (key searchSite) (key compareSite)
    (LibcFunction.definition s) (LibcMemcmp.definition c) Pointer.callLayouts
  exact ⟨initial,init,fun ok =>
    (contents_iff (Volatile.symbols (globalenv (linked s c))) initial).mp ok⟩

theorem unique : ((Static.image (linked s c)).prog_defs.map Prod.fst).Nodup := by
  change [key compareSite,key searchSite].Nodup
  decide

theorem exports :
    checkedImport (linked s c) (key compareSite) LibcMemcmp.prototype =
        some (LibcMemcmp.definition c) ∧
    checkedImport (linked s c) (key searchSite) LibcFunction.prototype =
        some (LibcFunction.definition s) :=
  ⟨(checkedImport_iff (unique s c)).mpr ⟨.head _,.head _,rfl⟩,
    (checkedImport_iff (unique s c)).mpr ⟨.tail _ (.head _),.tail _ (.head _),rfl⟩⟩

theorem swapped :
    checkedImport (linked s c) (key compareSite) LibcFunction.prototype = none ∧
    checkedImport (linked s c) (key searchSite) LibcMemcmp.prototype = none :=
  ⟨checkedImport_mismatch (exports s c).1 (by intro h; cases h),
    checkedImport_mismatch (exports s c).2 (by intro h; cases h)⟩

/-- The exact declaration and implementation can be recovered jointly
from any slot. In particular no third declaration, extra target body or
alternative prototype can satisfy the same lookup. -/
theorem lookup_iff (slot : Nat) (f : CFunc.{0}) (ty : Ctypes.type) (fn : function) :
    (programFindFunc declarations slot = some f ∧
      checkedImport (linked s c) (Static.poolId 0 slot) ty = some fn) ↔
      (slot = 0 ∧ f = compareDecl ∧ ty = LibcMemcmp.prototype ∧ fn = LibcMemcmp.definition c) ∨
      (slot = 1 ∧ f = searchDecl ∧ ty = LibcFunction.prototype ∧ fn = LibcFunction.definition s) := by
  constructor
  · rintro ⟨decl,checked⟩
    obtain ⟨_,here,sig⟩ := (checkedImport_iff (unique s c)).mp checked
    rcases List.mem_cons.mp here with first | second
    · have index : slot = 0 := Static.poolId_injective (congrArg Prod.fst first)
      subst slot
      have body := Ctypes.fundef.Internal.inj (CompCert4Lean.Common.AST.globdef.Gfun.inj
        (congrArg Prod.snd first))
      exact .inl ⟨rfl,Option.some.inj (decl.symm.trans compareFound),sig.symm.trans (by rw [body]; rfl),body⟩
    · have last := List.mem_singleton.mp second
      have index : slot = 1 := Static.poolId_injective (congrArg Prod.fst last)
      subst slot
      have body := Ctypes.fundef.Internal.inj (CompCert4Lean.Common.AST.globdef.Gfun.inj
        (congrArg Prod.snd last))
      exact .inr ⟨rfl,Option.some.inj (decl.symm.trans searchFound),sig.symm.trans (by rw [body]; rfl),body⟩
  · rintro (⟨rfl,rfl,rfl,rfl⟩|⟨rfl,rfl,rfl,rfl⟩)
    · exact ⟨compareFound,(exports s c).1⟩
    · exact ⟨searchFound,(exports s c).2⟩

/-- A client needs the same definition at the same slot in the actual
linked image. Derive the complete argument evaluation and the execution
of the call from saved source variables and the callee return rule. -/
theorem invoke {p : program} {site : CallSite} {fn : function} {ps : List Binding}
    {vars : List (Type × Option Nat)} {args : List expr} {ret : Ctypes.type}
    {m : mem} {e : env} {le : temp_env} {xi : ExternalCalls} {n : Nat} {post : ReturnPost}
    {cost : RStore [StepCost,Storage]}
    (distinct : ((Static.image p).prog_defs.map Prod.fst).Nodup)
    (found : checkedImport p (key site) (.Tfunction (ps.map Binding.type) ret cc_default) = some fn)
    (visible : PTree.get (key site) e = none)
    (matching : LibcRegistry.argumentsMatch vars args (ps.map Binding.type))
    (held : LibcRegistry.saved le vars (actuals ps))
    (body : Returns standard cost n xi (globalenv p) (.Internal fn) (actuals ps) m post)
    (caller : function) (k : cont) (dst : ident) :
    Resource.Executes standard (invocationCost standard pureCosts cost) n xi (globalenv p)
      caller k e le m (callCode (some dst) (key site) (ps.map Binding.type) ret args)
      (fun tr out after => ∃ v, out = PTree.set dst v le ∧ post tr v after) :=
  Resource.Executes.call (standard_tick _) (checkedImport_resolves distinct found visible)
    (LibcRegistry.saved_exact ps matching held) body (fun _ _ _ done => ⟨_,rfl,done⟩)

open LeanC.LibcScan
variable {n start : Nat} {h : CHeap scalarTarget} {count : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩} {xs : Bytes n}
    {ids : Blocks} {m : mem} {e : env} {le : temp_env}

theorem search {needle : Int}
    (fits : start + n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i)) (arg : InRange .s32 needle)
    (world : Realizes h ids m) (agree : Agrees h (LibcBuffer.contents ref xs start) ids m)
    (visible : PTree.get (key searchSite) e = none)
    (held : LibcRegistry.saved le (LibcRegistry.vars compareLib)
      (LibcFunction.arguments (ids ref.id) start n needle))
    (xi : ExternalCalls) (caller : function) (k : cont) (dst : ident) :
    callResolves declarations searchSite.slot searchSite.signature
      searchSite.declaredTime searchSite.declaredMem ∧
    CExpr.ResourceProof (searchBudget n) searchCall ∧
    (searchBudget n).coversCall (LibcRegistry.callerScope compareLib) searchSite
      (SizedCall.activation LibcMemchr.probeExpr 3 n) ∧
    Resource.Executes standard (invocationCost standard pureCosts LibcClient.calleeCost)
      n xi (globalenv (linked s c)) caller k e le m
      (callCode (some dst) (key searchSite) (LibcFunction.params.map Prod.snd) voidPtr
        (LibcRegistry.args compareLib))
      (fun tr out after => ∃ v, out = PTree.set dst v le ∧
        LibcClient.result ref xs ids start needle m tr v after) := by
  have size : InRange .u64 n := by
    have bound := extent_bound ref fits
    change 0 ≤ (n : Int) ∧ (n : Int) < 18446744073709551616
    omega
  have actual := (LibcRegistry.interface compareLib (LibcFunction.deliver s).property).2.1
  exact ⟨⟨_,searchFound,funcMatchesCall_refl _⟩,(searchPaid n).1,(searchPaid n).2,
    invoke (ps := LibcFunction.bindings (ids ref.id) start arg size) (unique s c)
      (exports s c).2 visible actual held
      (LibcClient.returnsAt ref xs s _ fits range arg world agree xi) caller k dst⟩

def compareVars := LibcRegistry.variables compareParams compareArg
def compareArgs := LibcMemcmp.params.mapIdx fun i formal =>
  expr.Etempvar (tempId ((programFuncs declarations).length + i)) formal.2

theorem compare {count' : Int} {other : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count'⟩}
    {off : Nat} {ys : Bytes n} {w : Contents} (ok : ValidContents h w)
    (sa : LibcDifference.Slice w ref start xs) (sb : LibcDifference.Slice w other off ys)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (visible : PTree.get (key compareSite) e = none)
    (held : LibcRegistry.saved le compareVars
      (LibcMemcmp.arguments (ids ref.id) (ids other.id) start off n))
    (xi : ExternalCalls) (caller : function) (k : cont) (dst : ident) :
    callResolves declarations compareSite.slot compareSite.signature
      compareSite.declaredTime compareSite.declaredMem ∧
    CExpr.ResourceProof (compareBudget n) compareCall ∧
    (compareBudget n).coversCall compareScope compareSite
      (SizedCall.activation LibcLimits.difference 3 n) ∧
    Resource.Executes standard (invocationCost standard pureCosts LibcMemcmp.calleeCost)
      n xi (globalenv (linked s c)) caller k e le m
      (callCode (some dst) (key compareSite) (LibcMemcmp.params.map Prod.snd) (intType .s32) compareArgs)
      (fun tr out after => ∃ v, out = PTree.set dst v le ∧ LibcMemcmp.result xs ys m tr v after) := by
  let ps := [Binding.address LibcMemcmp.leftId .Tvoid (ids ref.id) (sizeWord start),
    .address LibcMemcmp.rightId .Tvoid (ids other.id) (sizeWord off),
    .mk LibcMemcmp.extentId (.integer (.fixed .u64)) n sa.length]
  have actual : LibcRegistry.argumentsMatch compareVars compareArgs (ps.map Binding.type) :=
    ⟨.readOnly,rfl,.readOnly,rfl,.scalar (.integer (.fixed .u64)),rfl,trivial⟩
  exact ⟨compareResolved,(comparePaid n).1,(comparePaid n).2,
    invoke (ps := ps) (unique s c) (exports s c).1 visible actual held
      (LibcMemcmp.returns c ok sa sb world agree xi _) caller k dst⟩

end Tests.LibcRegister
