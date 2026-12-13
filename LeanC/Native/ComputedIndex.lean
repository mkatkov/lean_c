import LeanC.StaticConstruction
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

def consumeIndex (id dst : ident) (s : StaticLiteral) (v : expr) : statement :=
  .Sset dst (indexed id s (.Ecast v (intType .u64)))

variable {ge : genv} {e : env} {le : temp_env} {m : mem} {b : block}

/-- The proof of the bound precedes widening to the pointer-sized type.
The resulting address is in the original block and has no wraparound. -/
theorem computed_current (lit : CheckedStaticLiteral) {values : Fin lit.source.count → Int}
    (ready : Initialized ge id lit.source m b values)
    (fresh : PTree.get id e = none) (i : Fin lit.source.count)
    {src : IntKind} {v : expr} (ty : typeof v = intType src) (fits : InRange src i.val)
    (eval : ExactValue ge e le m v (intValue src i.val)) :
    let wide := expr.Ecast v (intType .u64)
    let addr := Ptrofs.repr (zOfInt (offset lit.source i.val))
    typeof (indexed id lit.source wide) = intType lit.source.element.kind ∧
    Ptrofs.unsigned addr = zOfInt (offset lit.source i.val) ∧
    ExactLocation ge e le m (indexed id lit.source wide) b addr .Full ∧
    ExactValue ge e le m (indexed id lit.source wide) (intValue lit.source.element.kind (values i)) := by
  have cast := int_cast src .u64 fits m
  rw [← ty, convert_preserves (representable lit (Nat.le_of_lt i.isLt)).1] at cast
  dsimp only
  rw [← kind]
  exact ⟨rfl,index_current lit ready fresh i rfl (cast_exact _ eval cast)⟩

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
  obtain ⟨i,rfl,rfl⟩ := lookup_iff.mp read
  dsimp only
  rw [Int.toNat_natCast]
  exact computed_current lit ready fresh i ty fits eval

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
