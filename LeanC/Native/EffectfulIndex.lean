import LeanC.Native.CertifiedBinary
import LeanC.Native.CertifiedArrayField
import LeanC.Native.CertifiedComputedIndex

namespace LeanC.Native.Resource
open LeanC.Native.Aggregate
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
open CompCert4Lean.Common.Memdata (size_chunk align_chunk)
open CompCert4Lean.Common.Memtype (permission)
open CompCert4Lean.Common.Events (E0)

variable {d : ScalarDecl} {n : Nat} {I : Type w} {k : IntKind}
variable {scope : List Type} {S : Type} [IsCType S]
    {base : CVarRef (ScopedDraft scope) S}
    {source : CExpr (ScopedDraft scope) (CGlobalStaticMemoryBlock d.type n)}
    {path : List Nat} {fs : List Type} {u v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {ce : composite_env} {out : Selection × expr}
variable {ctx : ScopedDraft scope} {extras : Rules ctx.rs} {size : I → Nat}

namespace Index

open BinaryInteger (Operand)
variable (arg : Operand ctx extras size k)

@[instance_reducible] def context :=
  estimates ctx ((Arguments.cons arg .nil).extra ctx.store)

def bounds := (Arguments.cons arg .nil).bounds oneStepCosts

theorem costs (s : Nat) :
    let cost := bounds arg
    let old := arg.base.get (.tail .head)
    let space := cost.get (.tail .head)
    (cost.get .head).val s = (arg.base.get .head).val s + 3 ∧
    space.peak.val s = max (old.peak.val s) (old.retained.val s) ∧
    space.retained.val s = old.retained.val s := by
  unfold bounds
  rw [Arguments.bounds,Arguments.bounds]
  generalize arg.base = a
  cases a with | cons time rest =>
  cases rest with | cons bytes last =>
  cases last
  change 1 + (time.val s + (1 + 1)) = time.val s + 3 ∧
    max 0 (0 + max (bytes.peak.val s) (bytes.retained.val s + max 0 (0 + 0))) =
      max (bytes.peak.val s) (bytes.retained.val s) ∧
    0 + (bytes.retained.val s + (0 + 0)) = bytes.retained.val s
  simp
  omega

/-- Observe the selected position and value together with the state
after evaluating the subscript. This also admits nondeterministic inputs. -/
abbrev Observation (I : Type w) (n : Nat) :=
  I → temp_env → mem → CompCert4Lean.Common.Events.trace → temp_env → mem → Fin n → Int → Prop

def Result (d : ScalarDecl) (dst : ident) (observe : Observation I n)
    (i : I) (le : temp_env) (m : mem) : Post :=
  fun tr last after => ∃ mid j z, arg.post i le m tr mid after (j.val : Int) ∧
    observe i le m tr mid after j z ∧ scalarRange d.kind z ∧
    last = PTree.set dst (scalarDatum d.kind z) mid ∧
    (PTree.get dst last).bind (readBack d.kind) = some z

def code (dst : ident) (load : expr → expr) :=
  (Arguments.cons arg .nil).wrap (.Sset dst (load (BinaryInteger.read arg)))

theorem execute (d : ScalarDecl) (dst : ident) (observe : Observation I n) (load : expr → expr)
    (i : I) (xi : CompCert4Lean.Common.ExternalCalls.ExternalCalls) (g : genv) (fn : function)
    (cont : cont) (e : env) (le : temp_env) (m : mem)
    (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (start : arg.pre i xi g e le m)
    (ready : ∀ tr mid after x, arg.post i le m tr mid after x →
      ∃ j : Fin n, x = (j.val : Int) ∧ ∃ z, observe i le m tr mid after j z ∧
        scalarRange d.kind z ∧ ∀ ix : expr, typeof ix = intType k → InRange k x →
          ExactValue g e mid after ix (intValue k x) →
          ExactValue g e mid after (load ix) (scalarDatum d.kind z)) :
    Executes (required extras) (withExtras (bounds arg) (context arg).store)
      (size i) xi g fn cont e le m (code arg dst load) (Result arg d dst observe i le m) := by
  apply (Arguments.cons arg .nil).execute (base := oneStepCosts) (more := ctx.store)
    (code := .Sset dst (load (BinaryInteger.read arg))) tick (arg.ready_one start)
  intro tr mid after vs ev
  obtain ⟨x,out,_⟩ := arg.eval_one ev
  obtain ⟨j,rfl,z,observed,range,read⟩ := ready _ _ _ _ out
  obtain ⟨fits,value⟩ := BinaryInteger.read_exact (a := arg) (last := mid) out rfl g e after
  apply Executes.set (read _ rfl fits value)
  · apply tick
    rfl
  · rw [CompCert4Lean.Common.Events.E0_right]
    refine ⟨mid,j,z,out,observed,range,rfl,?_⟩
    erw [PTree.gss,Option.bind_some]
    exact read_back range

end Index

/-- The index may run arbitrary certified calls. The selected member
element must be initialized in the memory *returned* by the operand. -/
def certifyArrayAfterIn (cert : PathCorrect base source path u tag v ds ce out)
    (arg : BinaryInteger.Operand ctx extras size k) (resources : CExpr.ResourceProof ctx (.indexAt source rfl arg.source : CExpr (ScopedDraft scope) d.type))
    (dst : ident)
    (observe : Index.Observation I n)
    (tick : ∀ i, Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (small : FitsPointer ce (annotation (root u tag v ds)))
    (ok : PlainArray out.1 d n := by exact ⟨rfl,rfl⟩) :
    Certified (Index.context arg) extras (.indexAt source rfl arg.source : CExpr (ScopedDraft scope) d.type)
      (fun src stmt => src = .indexAt source rfl arg.source ∧ arg.origin arg.source arg.code ∧
        PathCorrect base source path u tag v ds ce out ∧ PlainArray out.1 d n ∧
        FitsPointer ce (annotation (root u tag v ds)) ∧ stmt = Index.code arg dst (indexedField d out.2))
      size (fun i xi ge e le m => arg.pre i xi ge e le m ∧
        ∀ tr mid after x, arg.post i le m tr mid after x →
          ∃ j : Fin n, x = (j.val : Int) ∧ ∃ z, observe i le m tr mid after j z ∧
            ArrayEntry base.toNat (root u tag v ds) ce out.2 d j z ge e after)
      (Index.Result arg d dst observe) := by
  refine ⟨resources.transfer rfl, _,Index.bounds arg,⟨rfl,arg.original,cert,ok,small,rfl⟩,?_⟩
  rintro i xi g fn cont e le m ⟨pre,safe⟩
  apply Index.execute arg d dst observe _ i xi g fn cont e le m (tick i) pre
  intro tr mid after x outcome
  obtain ⟨j,rfl,z,observed,init⟩ := safe _ _ _ _ outcome
  exact ⟨j,rfl,z,observed,init.2.1,fun _ ty fits eval => (cert.element_value small ok init).2 fits ty eval⟩

/-- Observe a global in the memory returned by the index. A table may
have been modified. The observation can depend on that exact outcome. -/
def certifyStaticAfterIn {γ : Type} [IsCType γ] (base : CExpr (ScopedDraft scope) γ)
    (lit : CheckedStaticLiteral) (arg : BinaryInteger.Operand ctx extras size k) (id dst : ident)
    (tick : ∀ i, Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (same : Static.resolve base = some lit.source := by rfl)
    (resources : CExpr.ResourceProof ctx (Static.computedExpr base same arg.source))
    (observe : Index.Observation I lit.source.count :=
      fun _ _ _ _ _ _ j z => z = Static.element lit.source j) :
    let load := fun ix => Static.indexed id lit.source (.Ecast ix (intType .u64))
    Certified (Index.context arg) extras (Static.computedExpr base same arg.source)
      (fun src stmt => src = Static.computedExpr base same arg.source ∧ arg.origin arg.source arg.code ∧
        Static.StorageCorrect lit.source id (Static.global lit.source) ∧
        stmt = Index.code arg dst load)
      size (fun i xi ge e le m => arg.pre i xi ge e le m ∧
        ∀ tr mid after x, arg.post i le m tr mid after x →
          ∃ j : Fin lit.source.count, x = (j.val : Int) ∧
            ∃ b values, Static.Initialized ge id lit.source after b values ∧ PTree.get id e = none ∧
              observe i le m tr mid after j (values j))
      (Index.Result arg (.integer lit.source.element) dst observe) := by
  intro load
  refine ⟨resources.transfer rfl, _,Index.bounds arg,⟨rfl,arg.original,Static.storage_correct lit id,rfl⟩,?_⟩
  rintro i xi g fn cont e le m ⟨pre,safe⟩
  apply Index.execute arg _ dst _ load i xi g fn cont e le m (tick i) pre
  intro tr mid after x outcome
  obtain ⟨j,rfl,b,values,init,visible,observed⟩ := safe _ _ _ _ outcome
  refine ⟨j,rfl,_,observed,?_,fun _ ty fits eval =>
    (Static.computed_current lit init visible j ty fits eval).2.2.2⟩
  change InRange lit.source.element.kind _
  rw [← Static.kind]
  exact init.range j

theorem Index.delivers (arg : BinaryInteger.Operand ctx extras size k) (dst : ident)
    (observe : Index.Observation I n) (kind : IntKind) :
    Delivers (Index.Result arg (.integer (.fixed kind)) dst observe) dst kind := by
  rintro _ _ _ _ _ _ ⟨_,_,z,_,_,range,rfl,_⟩
  exact ⟨z,range,PTree.gss _ _ _⟩

end LeanC.Native.Resource
