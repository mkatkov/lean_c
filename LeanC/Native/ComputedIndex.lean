import LeanC.Native.StaticCertificate
import LeanC.Native.Control

namespace LeanC.Native.Static
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.AST (globvar)

variable {Γ : Type u} [CContext Γ] {γ : Type} [IsCType γ] {sz : CIntSize} {sg : Bool}
    {base : CExpr Γ γ} {ix : CExpr Γ (CIntType sz sg)} {p : Control ix}
    {id dst : ident} {s : StaticLiteral} {x z : Int} {n : Nat} {bindings : IntegerBindings}

/-- The source uses the signed mathematical result of the subexpression.
A negative index fails even if its unsigned conversion would be in range. -/
def lookup (s : StaticLiteral) (x : Int) : Option Int :=
  (boundedIndex? s.count x).map (element s)

theorem lookup_domain (s : StaticLiteral) (x : Int) :
    (lookup s x).isSome ↔ 0 ≤ x ∧ x < (s.count : Int) := by
  rw [lookup, Option.isSome_map]
  exact boundedIndex?_domain _ _

theorem lookup_iff : lookup s x = some z ↔
    ∃ i : Fin s.count, x = (i.val : Int) ∧ element s i = z := by
  rw [lookup, Option.map_eq_some_iff]
  simp only [boundedIndex?_some]

theorem lookup_range (read : lookup s x = some z) : InRange s.element.kind z := by
  obtain ⟨i, _, rfl⟩ := lookup_iff.mp read
  rw [← kind]
  exact values_range _ _ (List.mem_of_getElem? (element_at s i))

/-- The computed source index selects the same existing static element
as the corresponding constant index after evaluation. -/
theorem lookup_selects (same : resolve base = some s) (read : lookup s x = some z) :
    ∃ i : Fin s.count, x = (i.val : Int) ∧ element s i = z ∧
      Selects s i (.index base ((resolve_type same).trans s.arrayType) i) := by
  obtain ⟨i, eq, item⟩ := lookup_iff.mp read
  exact ⟨i, eq, item, same, rfl, rfl, rfl⟩

def consumeIndex (id dst : ident) (s : StaticLiteral) (v : expr) : statement :=
  .Sset dst (indexed id s (.Ecast v (intType .u64)))

variable {ge : genv} {e : env} {le : temp_env} {m : mem} {b : block}

/-- The proof of the bound precedes widening to the pointer-sized type.
The resulting address is in the original block and has no wraparound. -/
theorem computed_load (lit : CheckedStaticLiteral) (ready : Initialized ge id lit.source m b)
    (fresh : PTree.get id e = none) (read : lookup lit.source x = some z)
    {src : IntKind} {v : expr} (ty : typeof v = intType src) (fits : InRange src x)
    (eval : ExactValue ge e le m v (intValue src x)) :
    let wide := expr.Ecast v (intType .u64)
    let addr := Ptrofs.repr (zOfInt (offset lit.source x.toNat))
    typeof (indexed id lit.source wide) = intType lit.source.element.kind ∧
    Ptrofs.unsigned addr = zOfInt (offset lit.source x.toNat) ∧
    ExactLocation ge e le m (indexed id lit.source wide) b addr .Full ∧
    ExactValue ge e le m (indexed id lit.source wide) (intValue lit.source.element.kind z) := by
  obtain ⟨i, rfl, rfl⟩ := lookup_iff.mp read
  have safe := Nat.le_of_lt i.isLt
  have cast := int_cast src .u64 fits m
  rw [← ty, convert_preserves (representable lit safe).1] at cast
  have wide := cast_exact (intType .u64) eval cast
  obtain ⟨unsigned, location⟩ := address_exact lit ready.symbol fresh rfl wide safe
  dsimp only
  rw [Int.toNat_natCast, ← kind]
  exact ⟨rfl, unsigned, deref_exact _ location,
    (index_exact lit ready fresh rfl wide (element_at lit.source i)).2⟩

/-- The same source operands and destination determine one program for
all inputs, including when the index itself requires control flow. -/
def computedExpr (base : CExpr Γ γ) (same : resolve base = some s)
    (ix : CExpr Γ (CIntType sz sg)) : CExpr Γ s.element.type :=
  .indexAt base ((resolve_type same).trans s.arrayType) ix

/-- A source read evaluates the selected control path and then checks
the signed result against the exact literal extent. -/
def Reads (s : StaticLiteral) (bindings : IntegerBindings) (p : Control ix) (z : Int) (n : Nat) : Prop :=
  ∃ x, Control.EvalIn bindings p x n ∧ lookup s x = some z

theorem reads_domain :
    (∃ z, Reads s bindings p z n) ↔
    ∃ x, Control.EvalIn bindings p x n ∧ 0 ≤ x ∧ x < (s.count : Int) := by
  constructor
  · rintro ⟨_, x, run, read⟩
    exact ⟨x, run, (lookup_domain _ _).mp (by rw [read]; rfl)⟩
  · rintro ⟨x, run, bound⟩
    exact ⟨_, x, run, (Option.some_get ((lookup_domain s x).mpr bound)).symm⟩

def result (s : StaticLiteral) (x : Int) (ok : 0 ≤ x ∧ x < (s.count : Int)) : Int :=
  (lookup s x).get ((lookup_domain s x).mpr ok)

theorem reads_result (run : Control.EvalIn bindings p x n) (ok : 0 ≤ x ∧ x < (s.count : Int)) :
    Reads s bindings p (result s x ok) n :=
  ⟨x, run, (Option.some_get _).symm⟩

structure ComputedCorrect (base : CExpr Γ γ) (s : StaticLiteral) (same : resolve base = some s)
    (p : Control ix) (source : CExpr Γ s.element.type) (id dst : ident)
    (g : globvar Ctypes.type) (code : statement) : Prop extends StorageCorrect s id g where
  original : source = computedExpr base same ix
  lowering : code = p.emit (consumeIndex id dst s)
  targetType : ∀ v, typeof (indexed id s (.Ecast v (intType .u64))) = intType s.element.kind
  execute : ∀ {bindings z n}, Reads s bindings p z n → Control.FreshFor dst bindings →
    ∀ {ge e le m b}, Initialized ge id s m b → PTree.get id e = none → IntegerMatches bindings le →
    let out := intValue s.element.kind z
    InRange s.element.kind z ∧ IntegerMatches bindings (PTree.set dst out le) ∧
    ∀ xi fn c, Silent xi ge (n+1) (.State fn code c e le m)
      (.State fn .Sskip c e (PTree.set dst out le) m)

theorem computed_correct (lit : CheckedStaticLiteral) (same : resolve base = some lit.source)
    (p : Control ix) (id dst : ident) :
    ComputedCorrect base lit.source same p (computedExpr base same ix) id dst (global lit.source)
      (p.emit (consumeIndex id dst lit.source)) := by
  refine ⟨storage_correct lit id, rfl, rfl, ?_, ?_⟩
  · intro v; rw [← kind]; rfl
  rintro bindings z n ⟨x, run, read⟩ free ge e le m b ready fresh env
  refine ⟨lookup_range read, ?_, ?_⟩
  · intro j k y slot
    exact (PTree.gso _ le (free j k y slot)).trans (env j k y slot)
  intro xi fn c
  apply Control.emitted run env
  intro v ty fits eval
  have loaded := (computed_load lit ready fresh read ty fits eval).2.2.2
  exact .next (loaded.step_set xi fn dst c) rfl (.done _)

end LeanC.Native.Static
