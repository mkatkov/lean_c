import Tests.TestUnifiedTable
import Tests.TestRegisteredContract
import Examples.SourceCall

/-! Does a context bound on writes enforce the corresponding semantic
clause on calls inside table subscripts? Use the existing source price
and account for all writes including stores of an unchanged value. -/
namespace TestContractContext
open LeanC LeanC.Clight LeanC.Native.Static LeanC.Contracts
open TestContractCore (destinations)
open Examples.CopyIndex (counts countLaw)

variable {lit : CheckedStaticLiteral} {u : Contents lit → Contents lit}
    {o : Contents lit → Int} {b : Returning lit u o}
    {scope : List Type} {ctx : ScopedDraft scope} {ref : Copy.Callee scope}
    {I : Type} {values : I → Contents lit} {index : I → Fin lit.source.count}

/-- Count stores in the table fragment. No return or dispatch contributes. -/
def prices (calls : List Type → CallSite → ExactCount) : SourceCharges ExactCount :=
  {counts calls with
    returning := fun _ => ⟨0⟩
    dispatch := ⟨0⟩
    copyPrefix := fun _ _ _ => ⟨0⟩}

private theorem count (p : SequentialProcess (Write lit) u) (calls) :
    (p.fold (fun op => (Write.assignment op).cost (CExpr.localCharge (prices calls))
      ⟨1⟩) CResource.seqCombine).val = (destinations p).length := by
  induction p with
  | one op => cases op; rfl
  | seq p q left right =>
    exact (congr (congrArg Nat.add left) right).trans
      (List.length_append (as := destinations p) (bs := destinations q)).symm

/-- A semantic interpretation for the computed price. The equality
is uniform in the model's invocation prices because these bodies have
no nested calls. -/
theorem price_exact {need} (admitted : Admitted b need) (calls) :
    ((CFunc.withSteps.{0} b admitted).price .steps 0 (prices calls)).val =
      (destinations b.action).length := by
  obtain ⟨p,r⟩ := b
  cases r with
  | cell j => exact count p calls

/-- In this expression the index is the only call. Get its price from
the admitted body. The caller supplies neither the count nor a log. -/
def limit (ctx : ScopedDraft scope) (ref : Copy.Callee scope)
    {need} (admitted : Admitted b need) (cap : Nat) :=
  let amount := (CFunc.withSteps.{0} b admitted).price .steps 0 (prices (fun _ _ => ⟨0⟩))
  ctx.limiting (prices (fun _ site => if site.slot = ref.toNat then amount else ⟨0⟩)) countLaw ⟨cap⟩

theorem limit_iff {need} (admitted : Admitted b need) (cap : Nat) :
    Copy.Prepared b ref values index (limit ctx ref admitted cap) ↔
      Copy.Prepared b ref values index ctx ∧ (destinations b.action).length ≤ cap := by
  let amount := (CFunc.withSteps.{0} b admitted).price .steps 0 (prices (fun _ _ => ⟨0⟩))
  let calls := fun (_ : List Type) (site : CallSite) =>
    if site.slot = ref.toNat then amount else ⟨0⟩
  let f := CFunc.withSteps.{0} b admitted
  let site : CallSite := ⟨ref.toNat,f.signature,f.declaredTime,f.declaredMem⟩
  have exactCall : calls scope site = amount := ite_eq_left rfl
  have charge : (calls scope site).val = (destinations b.action).length :=
    (congrArg ExactCount.val exactCall).trans (price_exact admitted _)
  constructor
  · intro h
    refine ⟨⟨h.admitted,h.domain,h.valid,h.selected,
      .derive h.invocation.accepted h.invocation.additional.1,(fun n => (h.accounted n).1),
      .derive h.resources.accepted h.resources.additional.1⟩,?_⟩
    exact charge ▸ h.invocation.additional.2
  · rintro ⟨h,ok⟩
    have bound := Nat.le_trans (Nat.le_of_eq charge) ok
    refine ⟨h.admitted,h.domain,h.valid,h.selected,
      .derive h.invocation.accepted ⟨h.invocation.additional,?_⟩,(fun n => ⟨h.accounted n,?_⟩),
      .derive h.resources.accepted ⟨h.resources.additional,?_⟩⟩
    · exact bound
    · exact Nat.le_of_eq ((price_exact admitted calls).trans charge.symm)
    · exact Nat.le_trans (Nat.le_of_eq (Nat.zero_add _)) bound

open TestUnifiedTable

def writeCap (cap : Nat) : Clause Unit Int (Contents lit) (List (Cell lit)) :=
  fun behavior => ∀ r, behavior r → r.history.length ≤ cap

/-- Adding a history clause to a checked function and limiting the call
through the context impose the same new obligation. Nonempty entry is
essential for recovering a static bound from the semantic clause. -/
theorem context_iff (cap : Nat) {need} (admitted : Admitted b need)
    (c : TableContract lit) (domain : ∃ s, c.requires () s)
    (base : Holds c writes (runs b (c.requires ()))
      (b.time Write.assignment Observe.expression) (b.cells Write.assignment Observe.expression)) :
    Copy.Prepared b ref values index (limit ctx ref admitted cap) ↔
      Copy.Prepared b ref values index ctx ∧
      Holds (c.extend (writeCap cap)) writes (runs b (c.requires ()))
        (b.time Write.assignment Observe.expression) (b.cells Write.assignment Observe.expression) := by
  rw [limit_iff, extend_iff]
  refine and_congr_right fun _ => ⟨fun ok => ⟨base,?_⟩,?_⟩
  · rintro _ ⟨_,_,rfl⟩
    exact ok
  · obtain ⟨s,allowed⟩ := domain
    exact fun pair => pair.2 _ ⟨s,allowed,rfl⟩

section
open Examples.CopyIndex
open TestContractCore.Example

/-- All three bounds are independent. The two writes count even if the
entry table happens to be constant. -/
theorem writer_limits (work space cap : Nat) :
    Copy.Prepared twice callee data id (limit (budget work space) callee twice_ready.admitted cap) ↔
      (17 ≤ work ∧ 3 ≤ space) ∧ 2 ≤ cap := by
  refine Iff.trans (limit_iff twice_ready.admitted cap) (and_congr_left' ?_)
  apply Iff.trans (Copy.fits_iff twice callee data id work space)
  exact ⟨fun h => h.2.2.2.2,fun h => ⟨twice_ready.admitted.writable,twice_ready.domain,
    twice_ready.valid,twice_ready.selected,h⟩⟩

theorem writer_checked (cap : Nat) :
    Holds ((lift spec).extend (writeCap cap)) writes (runs twice spec.requires)
      (twice.time Write.assignment Observe.expression) (twice.cells Write.assignment Observe.expression) ↔
      2 ≤ cap := by
  have semantic := ((table_iff _ spec twice).mp writer.valid).checked.toHolds
  have both := context_iff (ctx := budget 17 3) (ref := callee) (values := data) (index := id)
    cap twice_ready.admitted (lift spec) writer.valid.domain semantic
  have old := ((limit_iff (ctx := budget 17 3) twice_ready.admitted 2).mp
    ((writer_limits 17 3 2).mpr (by decide))).1
  exact ⟨fun h => ((writer_limits 17 3 cap).mp (both.mpr ⟨old,h⟩)).2,
    fun h => (both.mp ((writer_limits 17 3 cap).mpr ⟨by decide,h⟩)).2⟩

open TestRegisteredContract TestRegisteredContract.Trial

private theorem length_eq (a : SequentialProcess (Write lit) u) :
    (destinations a).length = Copy.writes a := by
  induction a with
  | one w => cases w; rfl
  | seq x y l r =>
    exact List.length_append.trans (congr (congrArg Nat.add l) r)

/-- Under substitution the exact three thresholds follow from the
published history. No assumption about the implementation's own price
is needed. The context derives it again from the selected body. -/
theorem published_limits {p : CProgram.{0}} {slot : Nat}
    {update : Contents Examples.CopyIndex.lit → Contents Examples.CopyIndex.lit}
    {observe : Contents Examples.CopyIndex.lit → Int}
    {body : Returning Examples.CopyIndex.lit update observe}
    {paid : Admitted body requiresBody}
    (found : programFindFunc p slot = some (.withSteps body paid))
    (pub : Publishes p slot (constantContext []) promised) (work space cap : Nat) :
    let ctx := (ScopedDraft.empty (scopeOf p)).requiring
      (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ space)
    Copy.Prepared body (reference found) Input.state Input.index
      (limit ctx (reference found) paid cap) ↔
        (17 ≤ work ∧ 3 ≤ space) ∧ 2 ≤ cap := by
  intro ctx
  obtain ⟨base,post,_⟩ := client found pub
  obtain ⟨i⟩ := base.domain
  have order := (post i).2.2
  have n : Copy.writes body.action = 2 := (length_eq body.action).symm.trans
    (congrArg List.length order)
  refine Iff.trans (limit_iff (ctx := ctx) (ref := reference found)
    (values := Input.state) (index := Input.index) paid cap) ?_
  rw [length_eq, n]
  refine and_congr_left' ?_
  refine Iff.trans (Copy.fits_iff body (reference found) Input.state Input.index work space) ?_
  rw [n]
  exact ⟨fun h => h.2.2.2.2,fun h =>
    ⟨base.admitted.writable,base.domain,base.valid,base.selected,h⟩⟩

/-- A write bound cannot enforce arbitrary clauses. At every cap the
same context treats the two equally priced calls alike, even though the
replacement in the third registry fails the return dependency check. -/
theorem price_blind (cap : Nat) :
    let ctx := limit (constantContext slots) callee twice_ready.admitted cap
    (Copy.Prepared twice callee data id ctx ↔
      Copy.Prepared wrong callee data (fun _ => middle) ctx) ∧
    Publishes registry 0 (constantContext []) promised ∧
    ¬ Publishes bad 0 (constantContext []) promised := by
  intro ctx
  refine ⟨?_,original,wrong_rejected⟩
  have same : ctx = limit (constantContext slots) callee wrongReady cap := rfl
  have first := limit_iff (ctx := constantContext slots) (ref := callee)
    (values := data) (index := id) twice_ready.admitted cap
  have third := limit_iff (ctx := constantContext slots) (ref := callee)
    (values := data) (index := fun _ => middle) wrongReady cap
  rw [← same] at third
  exact first.trans ((and_congr_left' (iff_of_true twice_ready same_syntax.2.2.2.1)).trans third.symm)

end
end TestContractContext
