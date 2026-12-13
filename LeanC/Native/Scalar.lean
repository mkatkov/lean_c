import LeanC.Native.BinaryInteger

namespace LeanC.Native
open LeanC.Clight.Model
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.Values (val)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (posOfNat)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def tempId (slot : Nat) := posOfNat (slot + 1)

open LeanC.Clight.IntegerModel

/-- As in the source declaration, a character byte is represented by U8. -/
def integerLiteral (k : IntKind) (x : Int) : expr :=
  match k with
  | .s64 | .u64 => .Econst_long (longWord x) (intType k)
  | _ => .Econst_int (word x) (intType k)

def intCastCode (k : IntKind) (x : expr) := expr.Ecast x (intType k)

/-- Both the typed source operation and the pure tree supply the promoted kind. -/
def intUnaryCode (op : UnaryIntOp) (promoted : IntKind) (x : expr) :=
  expr.Eunop (unaryOperator op) x (intType (unaryResultKind op promoted))

open LeanC.Clight Resource

/-- A slot can be a temporary in the caller or a parameter stored in a
Clight frame. All operators use the same lowering in both environments. -/
def lowerIntegerWith (slot : Nat → IntKind → expr) : IntTree → expr
  | .intLit k x => integerLiteral k x
  | .intSlot k i => slot i k
  | .intCast k a => intCastCode k (lowerIntegerWith slot a)
  | .intUnary op a => intUnaryCode op (promoteInt (integerKind a)) (lowerIntegerWith slot a)
  | .intRing op l r => (BinaryInteger.ring op (common_promoted (integerKind l) (integerKind r))).node
      (lowerIntegerWith slot l) (lowerIntegerWith slot r)
  | .intDiv op l r => (BinaryInteger.division op (common_promoted (integerKind l) (integerKind r))).node
      (lowerIntegerWith slot l) (lowerIntegerWith slot r)
  | .intBit op l r => (BinaryInteger.bitwise op (common_promoted (integerKind l) (integerKind r))).node
      (lowerIntegerWith slot l) (lowerIntegerWith slot r)
  | .intCompare op l r => (BinaryInteger.compare op (common_promoted (integerKind l) (integerKind r))).node
      (lowerIntegerWith slot l) (lowerIntegerWith slot r)
  | .intShift op l r => (BinaryInteger.shift (j := integerKind r) op (promote_idem (integerKind l))).node
      (lowerIntegerWith slot l) (lowerIntegerWith slot r)

theorem lowerIntegerWith_type {slot : Nat → IntKind → expr}
    (typed : ∀ i k, typeof (slot i k) = intType k) (t : IntTree) : typeof (lowerIntegerWith slot t) = intType (integerKind t) := by
  cases t with
  | intLit k => cases k <;> rfl
  | intSlot k i => exact typed i k
  | _ => rfl

def lowerInteger := lowerIntegerWith (fun i k => .Etempvar (tempId i) (intType k))

theorem lowerInteger_type (t : IntTree) : typeof (lowerInteger t) = intType (integerKind t) :=
  lowerIntegerWith_type (fun _ _ => rfl) t

/-- Both the small I32/U8 language and the full integer language use
the same Clight compiler. The embedding preserves the source operations. -/
def lower (t : Tree) : expr := lowerInteger t.toInteger

theorem lower_type (t : Tree) : typeof (lower t) = scalarType (resultKind t) := by
  rw [lower, lowerInteger_type, Tree.toInteger_kind]
  cases resultKind t <;> rfl

theorem lower_neg (a : Tree) :
    lower (.neg a) = .Eunop .Oneg (lower a) (scalarType .signedInt) := by
  rw [lower, Tree.toInteger, lowerInteger, lowerIntegerWith, Tree.toInteger_kind]
  cases resultKind a <;> rfl

theorem lower_binary (op : Op) (a b : Tree) :
    lower (.binary op a b) =
      .Ebinop (targetOp op) (lower a) (lower b) (scalarType .signedInt) := by
  cases op <;> simp only [lower, Tree.toInteger, lowerInteger, lowerIntegerWith,
    BinaryInteger.node, BinaryInteger.target, Tree.toInteger_kind] <;>
    cases resultKind a <;> cases resultKind b <;> rfl

/-- Only initialized source slots constrain Clight. Other temporaries are available
for intermediate results. -/
def Matches (lookup : Nat → Option Int) (le : temp_env) : Prop :=
  ∀ i x, lookup i = some x → PTree.get (tempId i) le = some (represent x)

def ExactValue (ge : genv) (e : env) (le : temp_env) (m : mem) (a : expr) (x : val) : Prop :=
  ∀ v, eval_expr ge e le m a v ↔ v = x

abbrev Exact (ge : genv) (e : env) (le : temp_env) (m : mem) (a : expr) (x : Int) : Prop :=
  ExactValue ge e le m a (represent x)

variable {ge : genv} {e : env} {le : temp_env} {m : mem}

theorem temp_exact {i x} (ty : Ctypes.type) (init : PTree.get i le = some x) :
    ExactValue ge e le m (.Etempvar i ty) x := by
  intro v
  constructor
  · intro ev
    cases ev with
    | eval_Etempvar _ _ _ h => exact Option.some.inj (h.symm.trans init)
    | eval_Elvalue _ _ _ _ _ loc _ => cases loc
  · rintro rfl
    exact .eval_Etempvar _ _ _ init

theorem literal_exact (ty : Ctypes.type) (x : Int) :
    Exact ge e le m (.Econst_int (word x) ty) x := by
  intro v
  constructor
  · intro ev
    cases ev with
    | const_int => rfl
    | eval_Elvalue _ _ _ _ _ loc _ => cases loc
  · rintro rfl
    exact .const_int _ _

theorem unary_exact {a : expr} {x z op} (ty : Ctypes.type) (operand : ExactValue ge e le m a x)
    (operation : Cop.sem_unary_operation op x (typeof a) m = some z) :
    ExactValue ge e le m (.Eunop op a ty) z := by
  intro v
  constructor
  · intro ev
    cases ev with
    | unary _ _ _ _ _ ha hop =>
      rw [(operand _).mp ha] at hop
      exact Option.some.inj (hop.symm.trans operation)
    | eval_Elvalue _ _ _ _ _ loc _ => cases loc
  · rintro rfl
    exact .unary _ _ _ _ _ ((operand _).mpr rfl) operation

theorem binary_exact {a b : expr} {x y z op} (ty : Ctypes.type)
    (lhs : ExactValue ge e le m a x) (rhs : ExactValue ge e le m b y)
    (operation : Cop.sem_binary_operation ge.genv_cenv op
      x (typeof a) y (typeof b) m = some z) :
    ExactValue ge e le m (.Ebinop op a b ty) z := by
  intro v
  constructor
  · intro ev
    cases ev with
    | binary _ _ _ _ _ _ _ ha hb hop =>
      rw [(lhs _).mp ha, (rhs _).mp hb] at hop
      exact Option.some.inj (hop.symm.trans operation)
    | eval_Elvalue _ _ _ _ _ loc _ => cases loc
  · rintro rfl
    exact .binary _ _ _ _ _ _ _ ((lhs _).mpr rfl) ((rhs _).mpr rfl) operation

theorem cast_exact {a : expr} {x z} (ty : Ctypes.type) (operand : ExactValue ge e le m a x)
    (operation : Cop.sem_cast x (typeof a) ty m = some z) :
    ExactValue ge e le m (.Ecast a ty) z := by
  intro v
  constructor
  · intro ev
    cases ev with
    | cast _ _ _ _ ha hop =>
      rw [(operand _).mp ha] at hop
      exact Option.some.inj (hop.symm.trans operation)
    | eval_Elvalue _ _ _ _ _ loc _ => cases loc
  · rintro rfl
    exact .cast _ _ _ _ ((operand _).mpr rfl) operation

private theorem byte_result {x z : Int} (h : checkedByte x = some z) :
    x = z ∧ Fits x := by
  rw [checkedByte_eq] at h
  split at h
  · refine ⟨Option.some.inj h, ?_⟩
    unfold Fits
    omega
  · contradiction

theorem lower_correct (t : Tree) {lookup : Nat → Option Int} (matchEnv : Matches lookup le)
    (ge : genv) (e : env) (m : mem) {z : Int} (result : meaning lookup t = some z) :
    Fits z ∧ Exact ge e le m (lower t) z := by
  induction t generalizing z with
  | slot i | byteSlot i =>
    simp only [meaning, bind1] at result
    cases found : lookup i with
    | none => rw [found] at result; contradiction
    | some x =>
      rw [found] at result
      first
      | obtain ⟨rfl, fits⟩ := checked_result (x := x) result
      | obtain ⟨rfl, fits⟩ := byte_result (x := x) result
      exact ⟨fits, temp_exact _ (matchEnv i x found)⟩
  | literal x =>
    obtain ⟨rfl, fits⟩ := checked_result (x := x) result
    exact ⟨fits, literal_exact _ x⟩
  | byteLiteral n =>
    obtain ⟨rfl, fits⟩ := byte_result (x := n) result
    exact ⟨fits, literal_exact _ n⟩
  | neg a ih =>
    change bind1 checkedNeg (meaning lookup a) = some z at result
    cases h : meaning lookup a with
    | none => rw [h] at result; contradiction
    | some x =>
      rw [h] at result
      obtain ⟨rfl, fits⟩ := checked_result (x := -x) result
      rw [lower_neg]
      refine ⟨fits, unary_exact _ (ih h).2 ?_⟩
      rw [lower_type]
      exact unary_correct _ x m
  | binary op a b ia ib =>
    change bind2 (applyOp op) (meaning lookup a) (meaning lookup b) = some z at result
    cases ha : meaning lookup a <;> cases hb : meaning lookup b <;>
      rw [ha, hb] at result <;> try contradiction
    obtain ⟨hx, lhs⟩ := ia ha
    obtain ⟨hy, rhs⟩ := ib hb
    obtain ⟨fits, operation⟩ := binary_correct ge.genv_cenv m op (resultKind a) (resultKind b) hx hy result
    rw [lower_binary]
    refine ⟨fits, binary_exact _ lhs rhs ?_⟩
    rw [lower_type, lower_type]
    exact operation
  | promote a ih =>
    obtain ⟨fits, input⟩ := ih result
    refine ⟨fits, cast_exact (a := lower a) _ input ?_⟩
    rw [lower_type]
    exact cast_correct _ .signedInt z m
  | narrow a ih =>
    cases ha : meaning lookup a with
    | none => simp [meaning, ha, bind1] at result
    | some x =>
      simp only [meaning, ha, bind1, byteValue, zmod,
        Int.fmod_eq_emod_of_nonneg _ (by decide : (0 : Int) ≤ 256), Option.some.injEq] at result
      subst z
      refine ⟨by unfold Fits; omega, cast_exact (a := lower a) _ (ih ha).2 ?_⟩
      rw [lower_type]
      exact cast_correct _ .unsignedByte x m

end LeanC.Native
