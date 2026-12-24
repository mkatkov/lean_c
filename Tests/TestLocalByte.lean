import Tests.TestLocalBinding
import Tests.TestLibcLinkSource
import Tests.TestProviderBehavior
import LeanC.Contract.Arguments
import Examples.SourceCall

/-! Parameterized call by value. The projections agree on their entire
signature and price, and disagree on the pair (1,2). -/
namespace Tests.LocalByte
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Contracts
open LeanC.Tests.LibcLink LeanC.LocalBinding Tests.ProviderBehavior
open TestImportBindings (Pair projection verifiedPair select)
open Examples.CopyIndex (leafCounts countLaw)

abbrev formals := params.map ScalarDecl.type
abbrev ps := ScalarDecl.parameters params
abbrev globals (right : Bool) := (programFuncs (provider right)).map CFunc.signature
abbrev scope (right : Bool) := Scope (globals right) formals

def call (right : Bool) : CExpr (ScopedDraft (scope right)) CUInt8Type :=
  (verifiedPair right).definition.invoke
    (localRef (show callResolves (provider right) 0 (CFunctionType ps false CUInt8Type)
      (fun _ => 2) (fun _ => 2) from resolves right) formals) rfl (localArg _ ps)

abbrev Byte := {z : Int // InRange .u8 z}
variable {ss : List Type}
abbrev Ref (ss : List Type) := CVarRef (ScopedDraft ss) CUInt8Type

def env (ref : Ref ss) (x : Byte) : IntegerBindings :=
  fun i => if i = ref.toNat then some (.u8,x.val) else none

def read (ref : Ref ss) : CheckedInteger (ScopedDraft ss) (env ref) (.fixed .u8) Subtype.val :=
  .temp _ ref (fun _ => by simp [env]; rfl) (fun x => x.property)

abbrev Use (ss : List Type) (out : Byte → Int) :=
  (ref : Ref ss) → CheckedInteger (ScopedDraft ss) (env ref) (.fixed .s32) out

def twice : Use ss (fun x => x.val + x.val) := by
  intro ref
  have eq (x : Byte) :
      CheckedInteger.mathResult .sumOp .s32 x.val x.val = x.val + x.val := by
    have promote : convertInt .s32 x.val = x.val := promotion_value x.property
    simp only [CheckedInteger.mathResult,promote]
    rfl
  have result := CheckedInteger.ring .sumOp (read ref) (read ref) (by
    intro x _
    change InRange .s32 (CheckedInteger.mathResult .sumOp .s32 x.val x.val)
    rw [eq]
    have h : 0 ≤ x.val ∧ x.val < 256 := x.property
    change -2147483648 ≤ x.val+x.val ∧ x.val+x.val < 2147483648
    omega)
  change CheckedInteger _ _ (.fixed .s32)
    (fun x : Byte => CheckedInteger.mathResult .sumOp .s32 x.val x.val) at result
  exact ⟨result.term,fun x => by simpa only [eq] using result.evaluates x⟩

def once : Use ss Subtype.val := fun ref => (read ref).promote

variable {out : Byte → Int}
abbrev saved (right : Bool) := fresh (scope right) CUInt8Type
abbrev Consumer (right : Bool) (out : Byte → Int) := Use (scope right ++ [CUInt8Type]) out

def body (right : Bool) (use : Consumer right out) :=
  bind (globals right) ps (call right) (fun ref => (use ref).term.expr)

theorem inventory (right : Bool) (use : Consumer right out) :
    (body right use).calls = [site] := by
  change exprCalls (call right) ++ exprCalls (use (saved right)).term.expr = _
  rw [(use (saved right)).term.no_calls,List.append_nil]
  cases right <;> rfl

/-- Writing the invocation twice makes two independent dispatches. -/
def repeated (right : Bool) : CExpr (ScopedDraft (scope right)) CInt32Type :=
  let arg : CExpr (ScopedDraft (scope right)) CInt32Type := .cast (call right) .promoteU8
  .binop CAddOp.add arg arg

def dispatches := {leafCounts with returning := fun _ => ⟨0⟩}

theorem sharing (right : Bool) :
    (body right twice).calls = [site] ∧ (body right twice).charges dispatches = ⟨1⟩ ∧
    exprCalls (repeated right) = [site,site] ∧
    (repeated right).operationCharges none dispatches = ⟨2⟩ := by
  cases right <;> exact ⟨rfl,rfl,rfl,rfl⟩

theorem inputs (right : Bool) :
    Arguments.slots (call right) = [(CUInt8Type,some 1),(CUInt8Type,some 2)] := by
  cases right <;> rfl

def answer (right : Bool) (xs : Pair) : Byte :=
  ⟨select right xs,by cases right; exact (xs 0).property; exact (xs 1).property⟩

def budget (right : Bool) (t m cap : Nat) :=
  ((ScopedDraft.empty (scope right)).requiring (fun w s => ∀ n, w.val n ≤ t ∧ s.val n ≤ m)).limiting
    ((registry right).spec.prices leafCounts 0) countLaw ⟨cap⟩

structure Checked (right : Bool) (use : Consumer right out) (c : Scalar.Spec params byte)
    (t m cap : Nat) : Prop where
  published : Scalar.Published (provider right) 0 c
  covered : (verifiedPair right).definition.Accounted (budget right t m cap) 0
  paid : (body right use).Paid (budget right t m cap)

theorem price (right : Bool) (n : Nat) :
    (body right twice).work.val n = 11 ∧ (body right twice).cells.val n = 5 ∧
      (body right twice).charges ((registry right).spec.prices leafCounts 0) = ⟨3⟩ := by
  cases right <;> exact ⟨rfl,rfl,rfl⟩

/-- The caller can change the continuation while keeping the provider,
count model and activation rule. Inspect the derived continuation charge
even when its implementation has no calls. -/
theorem ofPublished {right : Bool} {c : Scalar.Spec params byte} {t m : Nat}
    (use : Consumer right out) (pub : Scalar.Published (provider right) 0 c)
    (fit : ∀ n, (body right use).work.val n ≤ t ∧ (body right use).cells.val n ≤ m)
    (pureUse : ((body right use).second.operationCharges none
      ((registry right).spec.prices leafCounts 0)).val = 0) :
    Checked right use c t m 3 := by
  refine ⟨pub,?_,?_⟩
  · intro n
    cases right <;> exact ⟨trivial,Nat.le_refl _⟩
  · let model := (registry right).spec.prices leafCounts 0
    have first : ((body right use).first.operationCharges none model).val = 2 := by
      cases right <;> rfl
    have both : ((body right use).first.seqCharges (body right use).second model).val = 2 :=
      congr (congrArg Nat.add first) pureUse
    have extra (q : SourceCosts) (bound : (q model).val ≤ 2) :
        ((budget right t m 3).forActivation formals.length).requiresResources q :=
      ⟨⟨trivial,Nat.le.step bound⟩,trivial,Nat.add_le_add_right bound 1⟩
    apply (body right use).paidAt (sizes := fun _ => True) (t := t) (m := m)
    · funext w s
      change (True ∧ ∀ n, w.val n ≤ t ∧ s.val n ≤ m) = _
      simp [LocalBinding.Body.limitsAt]
    · exact fun n _ => fit n
    · exact extra _ (Nat.le_of_eq first)
    · exact extra _ (Nat.le_trans (Nat.le_of_eq pureUse) (Nat.zero_le _))
    · exact extra _ (Nat.le_of_eq both)

theorem checked_iff (right : Bool) (c : Scalar.Spec params byte) :
    Checked right twice c 11 5 3 ↔ Scalar.Published (provider right) 0 c :=
  ⟨Checked.published,fun pub => ofPublished twice pub
    (fun n => ⟨Nat.le_of_eq (price right n).1,Nat.le_of_eq (price right n).2.1⟩) rfl⟩

theorem single_use : Checked false once promise 8 5 3 :=
  ofPublished once accepts (fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩) rfl

theorem substitution : Checked false twice promise 11 5 3 ∧
    ¬ Checked true twice promise 11 5 3 ∧ Checked true twice second 11 5 3 := by
  simp only [checked_iff]
  exact ⟨accepts,rejects,badPublishes⟩

variable {right : Bool} {c : Scalar.Spec params byte} {t m cap : Nat} {use : Consumer right out}

theorem Checked.result (checked : Checked right use c t m cap) (xs : Pair) :
    c.ensures xs () (answer right xs).val () := by
  have ok := (Scalar.lookup_iff (p := provider right) (slot := 0)
    (b := projection right) (ready := (verifiedPair right).prepared) rfl).mp checked.published
  exact ok.ensures _ ⟨xs,rfl⟩

theorem necessary (checked : Checked right twice c t m cap) : 11 ≤ t ∧ 5 ≤ m ∧ 3 ≤ cap := by
  obtain ⟨ok,extra⟩ := (body right twice).accepted checked.paid
  obtain ⟨w,s,h⟩ := price right 0
  rw [← w,← s]
  exact ⟨(ok.2 0).1,(ok.2 0).2,Nat.le_trans (Nat.le_of_eq (congrArg ExactCount.val h.symm)) extra.2⟩

/-- Input frame for the two formal parameters after the provider slot. -/
def argument (xs : Pair) (i : Nat) : Option Byte :=
  if i = 1 then some (xs 0) else if i = 2 then some (xs 1) else none

/-- Interpret a byte projection by reading the selected *actual* slot.
The projection and its index are fixed by the registered provider. -/
def project (right : Bool) (xs : Pair) (e : CExpr (ScopedDraft (scope right)) CUInt8Type) :
    Option Byte := do
  let [site] := exprCalls e | none
  if site.slot != 0 then none else
    let some arg := Arguments.slotAt e (if right then 1 else 0) | none
    argument xs (← arg.2)

theorem forwards (right : Bool) (xs : Pair) :
    project right xs (call right) = some (answer right xs) := by
  cases right <;> rfl

/-- Evaluate the stored integer tree using the return value as the only
available binding. No native environment or expected result is an input. -/
def eval (right : Bool) (use : Consumer right out) (xs : Pair) : Option Int :=
  (project right xs (body right use).first).bind fun x =>
    intMeaning (env (saved right) x) (use (saved right)).term.tree

theorem eval_eq (right : Bool) (use : Consumer right out) (xs : Pair) :
    eval right use xs = some (out (answer right xs)) := by
  unfold eval
  rw [show (body right use).first = call right from rfl,forwards]
  exact ((use (saved right)).evaluates _).correct

def spec (right : Bool) (use : Consumer right out) (c : Scalar.Spec params byte) :
    Contract Pair Int Unit Empty Unit where
  requires _ _ := True
  ensures xs _ z _ := ∃ x : Byte, c.ensures xs () x.val () ∧ z = out x
  modifies _ _ _ := False
  history _ := True
  time := (body right use).work.val
  memory := (body right use).cells.val

def runs (right : Bool) (use : Consumer right out) : Behavior Pair Int Unit Unit :=
  fun r => eval right use r.input = some r.result

theorem Checked.source (checked : Checked right use c t m cap) :
    CContext.Satisfies (budget right t m cap) (spec right use c)
      (fun _ _ => False) (runs right use) (body right use).work (body right use).cells
      (body right use).charges := by
  obtain ⟨a,b⟩ := (body right use).accepted checked.paid
  refine ⟨?_,a,b⟩
  refine ⟨fun xs s _ => ⟨⟨xs,s,_,s,()⟩,eval_eq right use xs,rfl,rfl⟩,
    fun _ _ => trivial,?_,fun _ _ _ h => h.elim,fun _ _ => trivial,
    fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,by simp [spec]⟩
  intro r run
  exact ⟨_,checked.result r.input,Option.some.inj (Eq.trans (Eq.symm run) (eval_eq ..))⟩

theorem examples :
    eval false twice TestImportBindings.distinct = some 2 ∧
    eval true twice TestImportBindings.distinct = some 4 ∧
    eval false once TestImportBindings.distinct = some 1 := by
  rw [eval_eq,eval_eq,eval_eq]
  decide +kernel

end Tests.LocalByte
