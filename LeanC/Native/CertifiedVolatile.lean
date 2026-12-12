import LeanC.Native.VolatileGlobal
import LeanC.Native.VolatileResources
import LeanC.Native.EffectfulBranch

namespace LeanC.Native.Volatile
open LeanC.Native.Aggregate LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel LeanC.Clight.FloatModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events
open CompCert4Lean.Common.AST (ident memory_chunk type_of_chunk external_function)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def unqualify : (d : ScalarDecl) → ValidCast (CTypeQualificationVolatile d.type) d.type
  | .integer (.fixed i) => .readInteger i.size i.signed
  | .integer .character => .readChar
  | .floating f => .readFloat f

variable {Γ : Type u} [CContext Γ] {d : ScalarDecl}

def name (r : CVarRef Γ (CTypeQualificationVolatile d.type)) := tempId r.toNat
def source (r : CVarRef Γ (CTypeQualificationVolatile d.type)) : CExpr Γ d.type :=
  .cast (.var r) (unqualify d)

def Ready (r : CVarRef Γ (CTypeQualificationVolatile d.type)) (ge : genv) (e : env) (m : mem) :=
  PTree.get (name r) e = none ∧ ∃ b, Bound ge (name r) d.kind m b

/-- The register delivered by EF_vload already has the unqualified value
of the source conversion. There is no second access or rounding. -/
theorem unqualify_value (d : ScalarDecl) {x : Int} (range : scalarRange d.kind x) (m : mem) :
    Cop.sem_cast (scalarDatum d.kind x) (qualifiedScalar d.kind true) (scalarExprType d) m =
      some (scalarDatum d.kind x) := by
  cases d with
  | floating f => cases f <;> rfl
  | integer i =>
    have h := int_cast i.kind i.kind (x := x) range m
    rw [convert_preserves (show InRange i.kind x from range)] at h
    cases i with
    | character => exact h
    | fixed k => cases k <;> exact h

def get (r : CVarRef Γ (CTypeQualificationVolatile d.type)) (dst : ident) :=
  readCode d.kind (place (name r) d.kind) dst

def put (r : CVarRef Γ (CTypeQualificationVolatile d.type)) (rhs : expr) :=
  writeCode d.kind (place (name r) d.kind) rhs

/-- The original qualified variable, its result type, the statement and
both directions of the transition relation are part of the contract. -/
structure Correct (r : CVarRef Γ (CTypeQualificationVolatile d.type)) (dst : ident)
    (src : CExpr Γ d.type) (code : statement) : Prop where
  original : src = source r ∧ code = get r dst
  types : (global d.kind).gvar_info = qualifiedScalar d.kind true ∧
    type_is_volatile (global d.kind).gvar_info = true ∧
    access_mode (global d.kind).gvar_info = .By_value (scalarChunk d.kind) ∧
    qualifiedScalar d.kind false = scalarExprType d
  conversion : ∀ x, scalarRange d.kind x → ∀ m,
    Cop.sem_cast (scalarDatum d.kind x) (qualifiedScalar d.kind true) (scalarExprType d) m =
      some (scalarDatum d.kind x)
  step : ∀ {ge e m}, Ready r ge e m → Numeric (symbols ge) d.kind → ∀ le xi fn c tr next,
    step1 xi ge (.State fn code c e le m) tr next ↔
      ∃ out, Read d.kind (name r) Ptrofs.zero tr out ∧ next = .State fn .Sskip c e (PTree.set dst out le) m

theorem correct (r : CVarRef Γ (CTypeQualificationVolatile d.type)) (dst : ident) :
    Correct r dst (source r) (get r dst) := by
  have ty := layout (PTree.empty _) d.kind
  refine ⟨⟨rfl,rfl⟩,⟨rfl,ty.2.1,ty.2.2.1,scalar_unqualified d⟩,fun _ => unqualify_value d,?_⟩
  rintro ge e m ⟨visible,b,bound⟩ numeric le xi fn c
  exact read_step (bound.ready visible le) numeric xi fn c dst

theorem delivers (I : Type u) (k : IntKind) (id dst : ident) (ofs : ptrofs) :
    Delivers (fun _ : I => received (.scalarInt k) id ofs dst) dst k := by
  rintro i le m tr le' after ⟨x,_,_,_,range,rfl,_⟩
  exact ⟨result (.scalarInt k) x,range,PTree.gss _ _ _⟩

end LeanC.Native.Volatile

namespace LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Aggregate
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {d : ScalarDecl} {I : Type u}

/-- The environment chooses the volatile reply on each execution. No
assumed reply is included in the size measure or entry conditions. -/
def certifyVolatileReadIn (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    (size : I → Nat) (r : CVarRef (ScopedDraft scope) (CTypeQualificationVolatile d.type)) (resources : CExpr.ResourceProof ctx (Volatile.source r))
    (dst : ident)
    [Supports (eventHistory (Volatile.inputEvent d.kind (Volatile.name r) Ptrofs.zero)) extras ctx.store] :
    Certified ctx extras (Volatile.source r) (Volatile.Correct r dst) size
      (fun _ _ ge e _ m => Volatile.Ready r ge e m ∧ Volatile.Numeric (Volatile.symbols ge) d.kind)
      (fun _ => Volatile.received d.kind (Volatile.name r) Ptrofs.zero dst) := by
  refine ⟨resources.transfer rfl, Volatile.get r dst, oneStepCosts, Volatile.correct r dst, ?_⟩
  rintro i xi ge fn c e le m ⟨⟨visible,b,bound⟩,numeric⟩
  exact Volatile.execute_read (ctx := ctx) (extras := extras)
    (bound.ready visible le) numeric xi fn c dst (size i)

/-- Assign a checked integer of any width. The ordinary destination
conversion determines the exact value in the volatile store event. -/
def certifyVolatileIntegerStoreIn {src dst : IntegerDecl}
    {bindings : I → IntegerBindings} {value : I → Int}
    (ctx : ScopedDraft scope) (extras : Rules ctx.rs) (size : I → Nat)
    (r : CVarRef (ScopedDraft scope) (CTypeQualificationVolatile (ScalarDecl.integer dst).type))
    (rhs : CheckedInteger (ScopedDraft scope) bindings src value)
    [Supports (eventHistory (Volatile.outputEvent (ScalarDecl.integer dst).kind (Volatile.name r) Ptrofs.zero)) extras ctx.store]
    (resources : CExpr.ResourceProof ctx (.var r) (storeRhs rhs.term.expr)) :
    Certified ctx extras (.var r) (write := storeRhs rhs.term.expr)
      (fun a code => a = .var r ∧ ∃ arg, IntegerCorrect src rhs.term.expr bindings value arg ∧
        code = Volatile.put r arg)
      size (fun i _ ge e le m => Volatile.Ready r ge e m ∧ IntegerMatches (bindings i) le)
      (fun i => Volatile.sent (.scalarInt dst.kind) (Volatile.name r) Ptrofs.zero (convertInt dst.kind (value i))) := by
  let arg := certifyInteger rhs
  refine ⟨resources.transfer rfl, Volatile.put r arg.val, oneStepCosts, ⟨rfl,_,arg.property,rfl⟩, ?_⟩
  rintro i xi ge fn c e le m ⟨⟨visible,b,bound⟩,init⟩
  obtain ⟨range,_,ev⟩ := arg.property.evaluate i
  have cast := int_cast src.kind dst.kind range m
  rw [← arg.property.type_correct, ← show qualifiedScalar (.scalarInt dst.kind) false = intType dst.kind from
    scalar_unqualified (.integer dst)] at cast
  exact Volatile.execute_write (ctx := ctx) (extras := extras) (x := convertInt dst.kind (value i))
    (bound.ready visible le) (convert_range _ _) (ev init ge e m) cast xi fn c (size i)

theorem scalar_result {v} {obs}
    (h : ScalarResult d obs v) :
    ∃ x, scalarRange d.kind x ∧ v = scalarDatum d.kind x := by
  cases d with
  | integer i =>
    cases obs with
    | integerResult z => exact ⟨z,h.1,h.2.1⟩
    | floatResult => exact False.elim h
  | floating f =>
    cases obs with
    | integerResult => exact False.elim h
    | floatResult z =>
      obtain ⟨bits,_,eq⟩ := h
      refine ⟨bits.toNat, ?_, ?_⟩
      · cases f <;> exact ⟨Int.natCast_nonneg _,Int.ofNat_lt.mpr bits.isLt⟩
      · rw [ScalarDecl.kind, scalarDatum, BitVec.ofInt_natCast, BitVec.ofNat_toNat, BitVec.setWidth_eq]
        exact observe_float.mp eq

theorem scalar_cast (d : ScalarDecl) {x : Int} (h : scalarRange d.kind x) (m) :
    CompCert4Lean.Cfrontend.Cop.sem_cast (scalarDatum d.kind x) (scalarExprType d)
      (qualifiedScalar d.kind false) m = some (scalarDatum d.kind x) := by
  rw [scalar_unqualified]
  cases d with
  | floating f => cases f <;> rfl
  | integer i =>
    have cast := int_cast i.kind i.kind (x := x) h m
    rw [convert_preserves (show InRange i.kind x from h)] at cast
    exact cast

/-- For a checked scalar already converted to the destination type,
store its exact representation. Floating events preserve the full payload. -/
def certifyVolatileStoreIn {bindings : I → IntegerBindings} {value : I → d.Value}
    (ctx : ScopedDraft scope) (extras : Rules ctx.rs) (size : I → Nat)
    (r : CVarRef (ScopedDraft scope) (CTypeQualificationVolatile d.type))
    (rhs : CheckedScalarExpr (ScopedDraft scope) bindings d value .x86_64)
    [Supports (eventHistory (Volatile.outputEvent d.kind (Volatile.name r) Ptrofs.zero)) extras ctx.store]
    (resources : CExpr.ResourceProof ctx (.var r) (storeRhs rhs.term.expr)) :
    Certified ctx extras (.var r) (write := storeRhs rhs.term.expr)
      (fun a code => a = .var r ∧ ∃ arg, ScalarExprCorrect d rhs.term.expr bindings value arg ∧
        code = Volatile.put r arg)
      size (fun i _ ge e le m => Volatile.Ready r ge e m ∧ IntegerMatches (bindings i) le)
      (fun i le m tr le' after => ∃ x, scalarRange d.kind x ∧
        ScalarResult d (d.observe (value i)) (scalarDatum d.kind x) ∧
        Volatile.sent d.kind (Volatile.name r) Ptrofs.zero x le m tr le' after) := by
  let arg := certifyScalarExpr rhs
  refine ⟨resources.transfer rfl, Volatile.put r arg.val, oneStepCosts, ⟨rfl,_,arg.property,rfl⟩, ?_⟩
  rintro i xi ge fn c e le m ⟨⟨visible,b,bound⟩,init⟩
  obtain ⟨v,rep,ev⟩ := (arg.property.evaluate i).result
  obtain ⟨x,range,rfl⟩ := scalar_result rep
  have cast := scalar_cast d range m
  rw [← arg.property.type_correct] at cast
  apply Total.weaken (Volatile.execute_write (ctx := ctx) (extras := extras) (x := x)
    (bound.ready visible le) range (ev init ge e m) cast xi fn c (size i))
  rintro xs last ⟨⟨le',after,eq,done⟩,cost⟩
  exact ⟨⟨le',after,eq,x,range,rep,done⟩,cost⟩

end LeanC.Native.Resource
