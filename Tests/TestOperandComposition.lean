import LeanC.Native.CertifiedBinary
import LeanC.Native.OperationSequence

/-! When are two separately certified operands ready for a binary operator
or a call? The second must accept the first outcome and keep its result. -/

namespace TestOperandComposition
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open LeanC.Native.Aggregate
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    {I : Type u} {size : I → Nat} {d f : ScalarDecl}

/-- The first implication is the join of Certified.sequence after forgetting
the converted value. The second is the exact additional preservation premise
of Arguments.Ready. Both range over the actual intermediate state. -/
theorem pair_ready (a : Argument ctx extras size d) (b : Argument ctx extras size f)
    (i : I) (xi g e le m) :
    (Arguments.cons a (.cons b .nil)).Ready i xi g e le m ↔
      a.pre i xi g e le m ∧
      ∀ t mid changed x, a.post i le m t mid changed x →
        b.pre i xi g e mid changed ∧
        ∀ u last after y, b.post i mid changed u last after y →
          PTree.get a.slot last = PTree.get a.slot mid := by
  constructor
  · rintro ⟨start,next⟩
    refine ⟨start,fun t mid changed x h => ?_⟩
    obtain ⟨ready,kept⟩ := next t mid changed x h
    exact ⟨ready.1,fun u last after y out =>
      kept _ _ _ _ ⟨u,last,after,y,E0,[],out,⟨rfl,rfl,rfl,rfl⟩,rfl,rfl,rfl⟩⟩
  · rintro ⟨start,next⟩
    refine ⟨start,fun t mid changed x h => ?_⟩
    obtain ⟨ready,kept⟩ := next t mid changed x h
    refine ⟨b.ready_one ready,fun _ _ _ _ ev => ?_⟩
    obtain ⟨y,out,_⟩ := b.eval_one ev
    exact kept _ _ _ y out

private theorem outcome {i xi g e le m} {a : Argument ctx extras size d}
    (h : a.pre i xi g e le m) : ∃ t mid changed x, a.post i le m t mid changed x := by
  obtain ⟨xs,_,_,⟨mid,changed,_,x,out⟩,_⟩ :=
    Total.execution (a.execute i xi g (Main.functionOf [] .Sskip) .Kstop e le m h)
  exact ⟨events xs,mid,changed,x,out⟩

variable {env₁ env₂ : I → IntegerBindings} {x : I → d.Value} {y : I → f.Value}
    [SupportsPure extras ctx.store]

/-- For the entire checked scalar family, the join reduces to matching the
second bindings after the first assignment. Two live results may share a
temporary exactly when their Clight representations agree. -/
theorem checked_pair (size : I → Nat)
    (a : CheckedScalarExpr (ScopedDraft scope) env₁ d x .x86_64)
    (b : CheckedScalarExpr (ScopedDraft scope) env₂ f y .x86_64)
    (s r : ident)
    (ha : ∀ i, Control.FreshFor s (env₁ i)) (hb : ∀ i, Control.FreshFor r (env₂ i))
    (ca : CExpr.ResourceProof ctx a.term.expr) (cb : CExpr.ResourceProof ctx b.term.expr)
    (i : I) (xi g e le m) :
    let va := scalarDatum d.kind (d.stored (x i))
    let vb := scalarDatum f.kind (f.stored (y i))
    (Arguments.cons (Argument.checked (ctx := ctx) (extras := extras) (size := size) ctx.store a s ha ca)
      (.cons (Argument.checked ctx.store b r hb cb) .nil)).Ready i xi g e le m ↔
    IntegerMatches (env₁ i) le ∧ IntegerMatches (env₂ i) (PTree.set s va le) ∧
      (s ≠ r ∨ va = vb) := by
  intro va vb
  rw [pair_ready]
  constructor
  · rintro ⟨start,next⟩
    obtain ⟨t,mid,changed,z,out⟩ := outcome start
    obtain ⟨ready,kept⟩ := next t mid changed z out
    obtain ⟨u,last,after,q,other⟩ := outcome ready
    have same := kept u last after q other
    obtain ⟨⟨⟨_,_,v,rep,rfl⟩,_⟩,_⟩ := out
    obtain ⟨⟨⟨_,_,w,rep',rfl⟩,_⟩,_⟩ := other
    change PTree.get s (PTree.set r w (PTree.set s v le)) = PTree.get s (PTree.set s v le) at same
    rw [show v = va from scalar_stored rep] at ready same
    refine ⟨start,ready,?_⟩
    by_cases h : s = r
    · erw [h,PTree.gss,PTree.gss,show w = vb from scalar_stored rep'] at same
      exact .inr (Option.some.inj same.symm)
    · exact .inl h
  · rintro ⟨start,ready,ok⟩
    refine ⟨start,?_⟩
    rintro _ _ _ _ ⟨⟨⟨_,_,v,rep,rfl⟩,_⟩,_⟩
    rw [show v = va from scalar_stored rep]
    refine ⟨ready,?_⟩
    rintro _ _ _ _ ⟨⟨⟨_,_,w,rep',rfl⟩,_⟩,_⟩
    change PTree.get s (PTree.set r w (PTree.set s va le)) = PTree.get s (PTree.set s va le)
    by_cases h : s = r
    · erw [h,PTree.gss,PTree.gss,show w = vb from scalar_stored rep',ok.resolve_left (fun ne => ne h)]
    · exact PTree.gso _ _ h

private def noneBound (_ : Unit) : IntegerBindings := fun _ => none

private def one : CheckedInteger DraftCtx noneBound (.fixed .s32) (fun _ => 1) := .literal .s32 1
private def two : CheckedInteger DraftCtx noneBound (.fixed .s32) (fun _ => 2) := .literal .s32 2

private theorem fresh (s : ident) : ∀ i, Control.FreshFor s (noneBound i) := by
  intro _ _ _ _ h
  contradiction

private def first := one.scalar .x86_64
private def second := two.scalar .x86_64
private def lengthOf (_ : Unit) := 0

/-- Each assignment is covered and their source charges fit together.
The output of the first establishes the second entry condition. -/
private def sequential :=
  let p := first.prepare emptyDraft
  let q := second.prepare emptyDraft
  Certified.sequence (p.resources.seq q.resources)
    (p.assign lengthOf .nil) (q.assign lengthOf .nil) (p.covered lengthOf .nil)
    (fun _ _ _ _ _ _ _ _ _ _ out => out.2)

private def lhs := Argument.checked (ctx := emptyDraft) (extras := .nil) (size := lengthOf) .nil
  first (tempId 0) (fresh _) (first.prepare emptyDraft).resources

private def rhs (r : ident) := Argument.checked (ctx := emptyDraft) (extras := .nil) (size := lengthOf) .nil
  second r (fresh _) (second.prepare emptyDraft).resources

/-- The very same code is a certified sequence, but with both results
live the second destination must differ from the first. -/
theorem shared_slot (r : ident) (xi g e le m) :
    sequential.val = .Ssequence lhs.code (rhs (tempId 0)).code ∧
    ((BinaryInteger.operands lhs (rhs r)).Ready () xi g e le m ↔ tempId 0 ≠ r) := by
  refine ⟨rfl,?_⟩
  have criterion := checked_pair (ctx := emptyDraft) (extras := .nil) lengthOf first second
    (tempId 0) r (fresh _) (fresh _) (first.prepare emptyDraft).resources
    (second.prepare emptyDraft).resources () xi g e le m
  constructor
  · intro h
    exact (criterion.mp h).2.2.resolve_right (by decide)
  · intro ne
    exact criterion.mpr ⟨fun _ _ _ h => by contradiction,fun _ _ _ h => by contradiction, .inl ne⟩

/-- Coverage and joint charges alone cannot give even the sequence join.
The second assignment may require the result temporary to be unused.
Both entries are then possible together, but the first fills that slot. -/
theorem missing_join :
    let p := (first.prepare emptyDraft).assign lengthOf .nil
    let q := ((second.prepare emptyDraft).assign lengthOf .nil).withEntry
      (fun _ _ _ _ le _ => PTree.get (tempId 0) le = none)
    CExpr.SequenceProof emptyDraft first.term.expr none second.term.expr none ∧
      p.Covered ∧ q.Covered ∧
      (∀ i, ∃ xi g e le m, p.entry i xi g e le m ∧ q.entry i xi g e le m) ∧
      ¬ (∀ i xi g e le m, p.entry i xi g e le m →
          ∀ t mid changed, p.effects i le m t mid changed → q.entry i xi g e mid changed) := by
  intro p q
  have hp : p.Covered := (first.prepare emptyDraft).covered lengthOf .nil
  have both (i : Unit) : ∃ xi g e le m, p.entry i xi g e le m ∧ q.entry i xi g e le m := by
    obtain ⟨xi,g,e,_,m,_⟩ := hp.initialized i
    have start := (noneBound i).initialized []
    exact ⟨xi,g,e,_,m,start,start,rfl⟩
  refine ⟨(first.prepare emptyDraft).resources.seq (second.prepare emptyDraft).resources,
    hp,⟨hp.domain,fun i => ?_⟩,both,?_⟩
  · obtain ⟨xi,g,e,le,m,_,start⟩ := both i
    exact ⟨xi,g,e,le,m,start⟩
  · intro join
    obtain ⟨xi,g,e,le,m,start⟩ := hp.initialized ()
    obtain ⟨xs,_,_,⟨mid,changed,_,out⟩,_⟩ :=
      Total.execution (p.execute () xi g (Main.functionOf [] .Sskip) .Kstop e le m start)
    have free := (join () xi g e le m start (events xs) mid changed out).2
    obtain ⟨⟨_,_,v,_,rfl⟩,_⟩ := out
    cases (PTree.gss _ v le).symm.trans free

end TestOperandComposition
