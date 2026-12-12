import LeanC.Native.ArrayContents
import LeanC.Native.CertifiedExpression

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

variable {d : ScalarDecl} {n : Nat} {I : Type w}
variable {scope : List Type} {S : Type} [IsCType S]
    {base : CVarRef (ScopedDraft scope) S}
    {source : CExpr (ScopedDraft scope) (CGlobalStaticMemoryBlock d.type n)}
    {path : List Nat} {fs : List Type} {u v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {ce : composite_env} {out : Selection × expr}

def arrayPost (d : ScalarDecl) (z : Int) (dst : ident) (le : temp_env) (m : mem) : Post :=
  fun tr last after => tr = E0 ∧ after = m ∧ scalarRange d.kind z ∧
    last = PTree.set dst (scalarDatum d.kind z) le ∧
    (PTree.get dst last).bind (readBack d.kind) = some z

def arrayRead (d : ScalarDecl) (a : expr) (dst : ident) (index : expr) :=
  statement.Sset dst (indexedField d a index)

/-- Constant selection has the same Fin index in the original term,
the initialized memory contract and the Clight load. -/
def certifyArrayIndexIn (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] (size : I → Nat) (value : I → Int)
    (cert : PathCorrect base source path u tag v ds ce out)
    (index : Fin n) (resources : CExpr.ResourceProof ctx (.index source rfl index : CExpr (ScopedDraft scope) d.type))
    (dst : ident)
    (small : FitsPointer ce (annotation (root u tag v ds)))
    (ok : PlainArray out.1 d n := by exact ⟨rfl,rfl⟩) :
    Certified ctx extras (.index source rfl index : CExpr (ScopedDraft scope) d.type)
      (fun src code => src = .index source rfl index ∧ PathCorrect base source path u tag v ds ce out ∧
        PlainArray out.1 d n ∧ FitsPointer ce (annotation (root u tag v ds)) ∧
        code = arrayRead d out.2 dst (integerLiteral .u64 index.val))
      size (fun i _ ge e _ m =>
        ArrayEntry base.toNat (root u tag v ds) ce out.2 d index (value i) ge e m)
      (fun i => arrayPost d (value i) dst) := by
  refine ⟨resources.transfer rfl, _,pureCosts,⟨rfl,cert,ok,small,rfl⟩,?_⟩
  intro i xi ge fn k e le m init
  obtain ⟨fits,read⟩ := cert.element_value small ok init
  have loaded := read (le := le) (ix := integerLiteral .u64 index.val)
    fits rfl (integerLiteral_exact .u64 index.val)
  apply Total.weaken (include_context (ctx := ctx) (extras := extras)
    (value_resources loaded (size i) xi fn dst k))
  intro xs last h
  refine ⟨⟨_,_,h.1.result,h.1.silent,rfl,init.2.1,rfl,?_⟩,h.2⟩
  erw [PTree.gss,Option.bind_some]
  exact read_back init.2.1

variable {sz : CIntSize} {sg : Bool} {ix : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {bindings : I → IntegerBindings} {tests : I → Nat}

/-- The signed result of the selected path must designate an actual
element. This rules out negative and one-past indices before the cast. -/
theorem array_index_domain (p : Control ix) (env : IntegerBindings) (n tests : Nat) :
    (∃ i : Fin n, Control.EvalIn env p i.val tests) ↔
    ∃ x, Control.EvalIn env p x tests ∧ 0 ≤ x ∧ x < (n : Int) := by
  constructor
  · rintro ⟨i,h⟩
    exact ⟨_,h,Int.natCast_nonneg _,Int.ofNat_lt.mpr i.isLt⟩
  · rintro ⟨x,h,inside⟩
    obtain ⟨i,atIndex⟩ := Option.isSome_iff_exists.mp ((boundedIndex?_domain n x).mpr inside)
    rw [boundedIndex?_some.mp atIndex] at h
    exact ⟨i,h⟩

/-- The control proof accounts for tests and the final assignment.
It may select a different element on each input. -/
def certifyArrayIndexAtIn (ctx : ScopedDraft scope) (resources : CExpr.ResourceProof ctx (.indexAt source rfl ix : CExpr (ScopedDraft scope) d.type))
    (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] (size : I → Nat) (value : I → Int)
    (cert : PathCorrect base source path u tag v ds ce out)
    (p : Control ix) (index : I → Fin n) (dst : ident)
    (run : ∀ i, Control.EvalIn (bindings i) p (index i).val (tests i))
    (fresh : ∀ i, Control.FreshFor dst (bindings i))
    (small : FitsPointer ce (annotation (root u tag v ds)))
    (ok : PlainArray out.1 d n := by exact ⟨rfl,rfl⟩) :
    Certified ctx extras (.indexAt source rfl ix : CExpr (ScopedDraft scope) d.type)
      (fun src code => src = .indexAt source rfl ix ∧ PathCorrect base source path u tag v ds ce out ∧
        PlainArray out.1 d n ∧ FitsPointer ce (annotation (root u tag v ds)) ∧
        (∀ i, Control.EvalIn (bindings i) p (index i).val (tests i)) ∧
        code = p.emit (arrayRead d out.2 dst))
      size (fun i _ ge e le m =>
        ArrayEntry base.toNat (root u tag v ds) ce out.2 d (index i) (value i) ge e m ∧
        IntegerMatches (bindings i) le)
      (fun i le m tr last after => arrayPost d (value i) dst le m tr last after ∧
        IntegerMatches (bindings i) last) := by
  refine ⟨resources.transfer rfl, _,controlCosts p,⟨rfl,cert,ok,small,run,rfl⟩,?_⟩
  rintro i xi ge fn k e le m ⟨init,env⟩
  have steps : Silent xi ge (tests i + 1)
      (.State fn (p.emit (arrayRead d out.2 dst)) k e le m)
      (.State fn .Sskip k e (PTree.set dst (scalarDatum d.kind (value i)) le) m) := by
    apply Control.emitted (run i) env
    intro arg ty fits eval
    have loaded := (cert.element_value small ok init).2 fits ty eval
    exact .next (loaded.step_set xi fn dst k) rfl (.done _)
  apply Total.weaken (include_context (ctx := ctx) (extras := extras)
    (consume_resources (run i) steps (size i)))
  intro xs last h
  refine ⟨⟨_,_,h.1.result,⟨h.1.silent,rfl,init.2.1,rfl,?_⟩,?_⟩,h.2⟩
  · erw [PTree.gss,Option.bind_some]
    exact read_back init.2.1
  · intro j kind x found
    exact (PTree.gso _ le (fresh i j kind x found)).trans (env j kind x found)

end LeanC.Native.Resource
