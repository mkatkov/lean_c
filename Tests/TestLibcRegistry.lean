import LeanC.Contract.SizedCall
import Tests.TestLibcClient

/-!
Can a pointer prototype use the ordinary invocation and call pricing rules?
The declaration remains a leaf. Check its price against the actual source
activation, even though a leaf's Accounted predicate alone is vacuous.
-/
namespace Tests.LibcRegistry
open LeanC LeanC.BoundedScan LeanC.Tests.LibcLink
open LeanC.LibcMemchr LeanC.LibcLimits
open Examples.CopyIndex (countLaw)

def work := (returnTime (scanWork probeExpr)).val
def cells (n : Nat) := (scanCells probeExpr).val n + Memchr.formals.length
def body (n : Nat) : SourceCosts :=
  SourceCosts.activation (charges probeExpr n) Memchr.formals.length

theorem activation {ctx : ScopedDraft slots} {n : Nat}
    (paid : Admitted (ctx.forActivation Memchr.formals.length) probeExpr n) :
    ctx.requiresCost ⟨work⟩ ⟨cells⟩ ∧ ctx.requiresResources (body n) :=
  ⟨paid.accepted.2,paid.additional.2⟩

theorem body_loads (n : Nat) : (body n loads).val = n := by
  change (charges probeExpr n loads).val + 0 = n
  rw [counted,Nat.add_zero]
  exact Nat.mul_one _

/-- At one fixed ExactCount model, an installed body's one price cannot
both cover the length-one load and meet the length-zero cap. Both lengths
are representable. This does not rule out size-indexed models. -/
theorem fixed_price_insufficient (f : CFunc.{u}) (ok : f.Executable) (size : Nat) :
    ¬ (countLaw.covers (body 1 loads) (f.price ok size loads) ∧
      countLaw.covers (f.price ok size loads) (body 0 loads)) := by
  intro both
  have le : (body 1 loads).val ≤ (body 0 loads).val := countLaw.trans both.1 both.2
  rw [body_loads,body_loads] at le
  omega

variable (client : CProgram.{0})

abbrev callerScope :=
  (programFuncs (client.appendLibrary (Memchr.library work cells))).map CFunc.signature ++
    Memchr.formals

abbrev source := Memchr.call work cells client

def site : CallSite :=
  ⟨(programFuncs client).length, (Memchr.declaration work cells).signature, work, cells⟩

/-- Exactly one call at the shifted slot. Its operands are variables. -/
theorem only_call : exprCalls (source client) = [site client] := rfl

/-- Use the existing model, charging one for each byte read and one
for dispatch. Only the single resolved slot has a callee price. -/
def prices (quote : Nat) : SourceCharges ExactCount :=
  { loads with invoke := fun _ s => if s.slot = (site client).slot then ⟨quote⟩ else ⟨0⟩ }

def caller (n t m quote cap : Nat) :=
  ((ScopedDraft.empty (callerScope client)).requiring
    (fun w s => w.val n ≤ t ∧ s.val n ≤ m)).limiting (prices client quote) countLaw ⟨cap⟩

/-- A call-free probe is insensitive to the price of any import. This
lifts the expression rule through the scan and enclosing activation. -/
theorem reprice_activation {scope : List Type} {α : Type} [IsCType α]
    (probe : CExpr (ScopedDraft scope) α) (free : exprCalls probe = [])
    (arity n : Nat) {R : Type} [CResourceType R] [CResource R]
    (model : SourceCharges R) (calls : List Type → CallSite → R) :
    SourceCosts.activation (charges probe n) arity {model with invoke := calls} =
      SourceCosts.activation (charges probe n) arity model :=
  SizedCall.reprice_activation probe free arity n model calls

theorem reprice (n quote : Nat) : (body n (prices client quote)).val = n := by
  unfold body prices
  rw [reprice_activation probeExpr rfl]
  exact body_loads n

theorem expression_iff (n t m quote cap : Nat) :
    CExpr.ResourceProof (caller client n t m quote cap) (source client) ↔
    3 + work n + 1 ≤ t ∧ cells n ≤ m ∧ quote + 1 ≤ cap := by
  let ctx := caller client n t m quote cap
  have bill : ((prices client quote).invoke (callerScope client) (site client)).val = quote := by
    simp [prices]
  have cost : ((source client).operationCharges none (prices client quote)).val = quote + 1 := by
    change 0 + (0 + (0 + (((prices client quote).invoke (callerScope client) (site client)).val + 1))) = _
    simp only [bill,Nat.zero_add]
  have standard : ctx.standardAdmits (source client) ↔ 3 + work n + 1 ≤ t ∧ cells n ≤ m := by
    rw [ScopedDraft.standardAdmits_iff]
    change True ∧ exprTimeBound (source client) n ≤ t ∧ exprMemBound (source client) n ≤ m ↔ _
    rw [source,(Memchr.charges work cells client n).1,(Memchr.charges work cells client n).2,true_and]
  constructor
  · intro paid
    exact ⟨(standard.mp paid.accepted).1,(standard.mp paid.accepted).2,
      cost ▸ (show ((source client).operationCharges none (prices client quote)).val ≤ cap
        from paid.additional.2)⟩
  · rintro ⟨time,mem,limit⟩
    exact .derive (standard.mpr ⟨time,mem⟩) ⟨trivial,Nat.le_trans (Nat.le_of_eq cost) limit⟩

theorem covers_iff (n t m quote cap : Nat) :
    (caller client n t m quote cap).coversCall (callerScope client) (site client) (body n) ↔
    n ≤ quote := by
  change True ∧ (body n (prices client quote)).val ≤
    ((prices client quote).invoke (callerScope client) (site client)).val ↔ _
  rw [reprice,true_and]
  simp [prices]

/-- Check the complete invocation and actual activation under the same
context. A resource proof on the invocation alone accepts an underquote. -/
theorem caller_iff (n t m quote cap : Nat) :
    let ctx := caller client n t m quote cap
    CExpr.ResourceProof ctx (source client) ∧
      ctx.coversCall (callerScope client) (site client) (body n) ↔
    3 + work n + 1 ≤ t ∧ cells n ≤ m ∧ n ≤ quote ∧ quote + 1 ≤ cap := by
  dsimp only
  rw [expression_iff,covers_iff]
  exact ⟨fun ⟨⟨a,b,c⟩,d⟩ => ⟨a,b,d,c⟩,fun ⟨a,b,d,c⟩ => ⟨⟨a,b,c⟩,d⟩⟩

end Tests.LibcRegistry

namespace Tests.LibcRegistry
open LeanC LeanC.Native LeanC.Native.Resource LeanC.Native.Parameters LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Heap LeanC.Tests.LibcLink
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- A type correspondence for saved arguments. The source declaration
retains the pointee qualification, which is erased in Clight. This
relation by itself grants no permission to access any pointee. -/
inductive Represents : Type → Ctypes.type → Prop where
  | scalar (d : ScalarDecl) : Represents d.type (scalarExprType d)
  | pointer : Represents (CPointerType CVoidType) voidPtr
  | readOnly : Represents (CPointerType (CTypeQualificationConst CVoidType)) voidPtr

/-- Check each source variable at its original slot against one register.
A nonvariable operand needs an independent evaluation proof. -/
def variableSlot {scope : List Type} {α : Type} [IsCType α] :
    CExpr (ScopedDraft scope) α → Option Nat
  | .var v => some v.toNat
  | _ => none

def argumentsMatch : List (Type × Option Nat) → List expr → List Ctypes.type → Prop
  | [], [], [] => True
  | (a,some i) :: rest, arg :: args, t :: ts =>
    Represents a t ∧ arg = .Etempvar (tempId i) t ∧ argumentsMatch rest args ts
  | _, _, _ => False

def variables {ts scope : List Type} (ps : CVarScope ts)
    (args : (i : Fin ts.length) → @CExpr (ScopedDraft scope) _ (ts.get i) (ps.witnessAt i)) :=
  List.ofFn fun i => (ts.get i, @variableSlot scope _ (ps.witnessAt i) (args i))

/-- The frame supplies the conversion witness for each actual, including
the exact block and offset of a pointer. No loads are performed here. -/
theorem cast (a : Binding) (m : mem) :
    Cop.sem_cast a.datum a.type a.type m = some a.datum := a.self_cast m

def saved (le : temp_env) : List (Type × Option Nat) → List val → Prop
  | [], [] => True
  | (_,some i) :: rest, v :: vs => PTree.get (tempId i) le = some v ∧ saved le rest vs
  | _, _ => False

/-- This argument rule works for arbitrary slot order and repetition.
The source variables select the slots. The bindings supply both the types
and the values used by Clight. -/
theorem saved_exact {ge : genv} {e : env} {le : temp_env} {m : mem}
    {vars : List (Type × Option Nat)} {args : List expr}
    (ps : List Binding) (matchArgs : argumentsMatch vars args (ps.map Binding.type))
    (held : saved le vars (actuals ps)) :
    ExactArgs ge e le m args (ps.map Binding.type) (actuals ps) := by
  induction ps generalizing vars args with
  | nil =>
    cases vars with
    | nil => cases args <;> first | exact ExactArgs.nil | contradiction
    | cons head tail =>
      obtain ⟨ty,_|i⟩ := head <;> contradiction
  | cons a ps ih =>
    cases vars with
    | nil => contradiction
    | cons head tail =>
      obtain ⟨ty,_|i⟩ := head
      · contradiction
      cases args with
      | nil => contradiction
      | cons arg args =>
        obtain ⟨_,eq,more⟩ := matchArgs
        subst arg
        exact .cons (temp_exact a.type held.1) (cast a m) (ih more held.2)

open LeanC.LibcMemchr LeanC.LibcFunction LeanC.LibcScan LeanC.LibcLimits
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
variable (client : CProgram.{0}) {ctx : Nat → ScopedDraft slots} {p : program}

def vars := variables Memchr.params (Memchr.args work cells client)
def args :=
  let offset := ((programFuncs (client.appendLibrary (Memchr.library work cells))).map CFunc.signature).length
  params.mapIdx fun i formal => expr.Etempvar (tempId (offset + i)) formal.2

/-- Use the exact caller declaration and complete type of the delivered
library. Source slot and Clight symbol belong to different namespaces.
The client program supplies only a scope. Hosted linking is still open. -/
theorem interface (ok : Implements ctx p) :
    callResolves (client.appendLibrary (Memchr.library work cells)) (site client).slot
      (site client).signature work cells ∧
    argumentsMatch (vars client)
      (args client) (params.map Prod.snd) ∧
    Represents Memchr.VoidPtr voidPtr ∧
    checkedImport p symbol (.Tfunction (params.map Prod.snd) voidPtr cc_default) =
      some (definition ok.admitted) :=
  ⟨Memchr.imported work cells client,
    ⟨.readOnly,rfl,.scalar (.integer (.fixed .s32)),rfl,
      .scalar (.integer (.fixed .u64)),rfl,trivial⟩,.pointer,ok.checked⟩

/-- Price the sole import at its actual length. The declaration remains
a leaf, so check the body against coversCall explicitly. -/
theorem caller_paid (n : Nat) :
    let quote := (body n loads).val
    let ctx := caller client n (8 + n * 10) 4 quote (n+1)
    CExpr.ResourceProof ctx (source client) ∧
      ctx.coversCall (callerScope client) (site client) (body n) := by
  apply (caller_iff client ..).mpr
  rw [body_loads]
  have time : work n = 3 + n * 10 + 1 := congrArg (· + 1) (exact_work n)
  have space : cells n ≤ 4 := Nat.add_le_add_right (bounds n).2 3
  exact ⟨by omega,space,Nat.le_refl _,Nat.le_refl _⟩

/-- A zero-price assumption passes the leaf check even on positive
lengths. The scan's activation charge rejects this substitution. -/
theorem underquoted (n : Nat) (pos : 0 < n) :
    let ctx := caller client n (8 + n*10) 4 0 (n+1)
    CExpr.ResourceProof ctx (source client) ∧
      (Memchr.declaration work cells).Accounted ctx (site client).slot ∧
      ¬ ctx.coversCall (callerScope client) (site client) (body n) := by
  intro ctx
  refine ⟨(expression_iff ..).mpr ?_,(fun _ => trivial),fun bad => Nat.not_le.mpr pos ((covers_iff ..).mp bad)⟩
  have exactPrice := (expression_iff ..).mp (caller_paid client n).1
  exact ⟨exactPrice.1,exactPrice.2.1,by omega⟩

/-- Instantiating the caller theorem now requires only the contents of
the argument registers. Their indices refer to the original variables.
The same n determines the source budget and the third actual. -/
theorem invoke {n start : Nat} {h : CHeap scalarTarget} {count : Int}
    (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (xs : Bytes n)
    {c : Int} {ids : Blocks} {m : mem} (ok : Implements ctx p)
    (fits : start + n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i)) (arg : InRange .s32 c)
    (world : Realizes h ids m) (agree : Agrees h (LibcBuffer.contents ref xs start) ids m)
    {e : env} {le : temp_env} (visible : PTree.get symbol e = none)
    (held : saved le (vars client) (arguments (ids ref.id) start n c))
    (xi : ExternalCalls) (fn : function) (k : cont) (dst : ident) :
    let callCtx := caller client n (8+n*10) 4 (body n loads).val (n+1)
    (ctx n).requiresCost ⟨work⟩ ⟨cells⟩ ∧
    (ctx n).requiresResources (body n) ∧
    CExpr.ResourceProof callCtx (source client) ∧
    callCtx.coversCall (callerScope client) (site client) (body n) ∧
    Resource.Executes standard (invocationCost standard pureCosts LibcClient.calleeCost)
      n xi (globalenv p) fn k e le m
      (callCode (some dst) symbol (params.map Prod.snd) voidPtr (args client))
      (fun tr out after => ∃ v, out = PTree.set dst v le ∧ LibcClient.result ref xs ids start c m tr v after) := by
  have size : InRange .u64 n := by
    have limit := extent_bound ref fits
    change 0 ≤ (n : Int) ∧ (n : Int) < 18446744073709551616
    omega
  have callee := activation (ctx := ctx n) (ok.admitted n)
  have paid := caller_paid client n
  refine ⟨callee.1,callee.2,paid.1,paid.2,?_⟩
  exact LibcClient.invoke ref xs ok fits range arg world agree visible
    (saved_exact (bindings (ids ref.id) start arg size) (interface client ok).2.1 held) xi fn k dst

end Tests.LibcRegistry
