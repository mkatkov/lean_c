import Tests.TestRegisteredComposition

/-! One checked function with two different providers. Save a search
result, find a second byte, update it, then search the changed slice.
The final consumer reads through the original saved pointer. -/
namespace Tests.EffectfulComposition
open LeanC LeanC.LocalBinding LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Heap
open Tests.LibcRegister Tests.ArgumentBinding LeanC.LibcLimits

abbrev byte := LibcBuffer.byte
def writer : CFunc.{0} := .writer byte
def imports := declarations.addFunction writer
theorem imported : ProgramMeetsSpec imports := CProgram.appendWriter LibcRegister.registered byte

def usingWriter (choice : WriteThrough.Selection byte) : Pointer where
  globals := (programFuncs imports).map CFunc.signature
  ref := ⟨1,rfl⟩
  limits := LibcFunction.limitsAt
  ready := LibcFunction.ready
  use := .isNull
  writers _ := choice

abbrev search := usingWriter (WriteThrough.direct byte)

def request (choice : WriteThrough.Selection byte) (locals : List Type) (key : Int) (fits : InRange .s32 key) :
    (usingWriter choice).Request (search.scope ++ locals) where
  provider := ⟨1,rfl⟩
  slot := rfl
  buffer := ⟨3,rfl⟩
  base := rfl
  key := .literal .s32 key fits
  count := .temp ⟨5,rfl⟩
  needle _ _ := key
  size := id
  arguments _ _ len _ _ := ⟨.literal _ _ fits,.temp _ rfl len⟩

abbrev query := request (WriteThrough.direct byte)

def store (choice : WriteThrough.Selection byte) (locals : List Type)
    (v : Int) (fits : InRange .u8 v) (ok : choice.domain v) :
    (usingWriter choice).Update (search.scope ++ locals) where
  provider := ⟨2,rfl⟩
  declared := by change 2 < 3; decide
  distinct := by change 2 ≠ 1; decide
  term := .literal .u8 v fits
  value _ _ := v
  arguments _ _ _ _ := .literal _ _ fits
  admitted _ _ _ _ := ok

abbrev byteStore (locals : List Type) (v : Int) (fits : InRange .u8 v) :=
  store (WriteThrough.direct byte) locals v fits trivial

abbrev update := byteStore [Traversal.VoidPtr,Traversal.VoidPtr] 9 (by decide)

def usingProvider (choice : WriteThrough.Selection byte) (ok : choice.domain 9) :
    (usingWriter choice).Block :=
  Pointer.finish (.save (request choice [Traversal.VoidPtr] 3 (by decide))
    (.store (store choice [Traversal.VoidPtr,Traversal.VoidPtr] 9 (by decide) ok)
      (.save (request choice [Traversal.VoidPtr,Traversal.VoidPtr,CUInt8Type] 9 (by decide))
        (.observe _ _ .readByte))))

def client := usingProvider (WriteThrough.direct byte) trivial

abbrev bytes := RegisteredComposition.bytes
abbrev writeSite := WriteThrough.site update.provider

theorem inventory : client.body.calls = [searchSite,searchSite,writeSite,searchSite] := rfl

theorem measured (n : Nat) :
    client.body.work.val n = 43+30*n ∧ client.body.cells.val n = 11 := by
  let one := (query [Traversal.VoidPtr] 3 (by decide)).call
  let two := (query [Traversal.VoidPtr,Traversal.VoidPtr,CUInt8Type] 9 (by decide)).call
  change (searchCall.resource CExpr.work).val n + ((one.resource CExpr.work).val n +
    (10 + ((two.resource CExpr.work).val n + 10))) + 1 = _ ∧
    max ((searchCall.resource CExpr.scratch).val n)
      (max ((one.resource CExpr.scratch).val n) (max 2 (max ((two.resource CExpr.scratch).val n) 0)))
      + 4 + 3 = _
  rw [(searchCall.standard n).1,(searchCall.standard n).2,(one.standard n).1,
    (one.standard n).2,(two.standard n).1,(two.standard n).2]
  let probe := (BoundedScan.scanWork LibcMemchr.probeExpr).val n
  change exprTimeFn searchCall n + ((2+(probe+1)+1) + (10+((2+(probe+1)+1)+10))) + 1 = _ ∧
    max (exprMemFn searchCall n)
      (max (exprMemFn searchCall n) (max 2 (max (exprMemFn searchCall n) 0))) + 4 + 3 = _
  unfold probe
  rw [LibcPrice.time_eq,LibcPrice.space_eq,exact_work]
  exact ⟨by omega,rfl⟩

open Pointer.Continues

theorem changes (x : Int) : client.outcome bytes 2 x = ⟨.readByte,[(1,9)],True⟩ := by
  have hit : index bytes 2 3 = some 1 := by decide +kernel
  have later : index (replace bytes 1 9) 2 9 = some 1 := by decide +kernel
  simp only [client,usingProvider,Pointer.finish,Pointer.Block.outcome,outcome,request,id_eq,store,hit,later]
  rfl

theorem safe : client.Safe data original 0 bytes 2 7 := by
  refine client.safeOfFrame (by rw [changes]; trivial) ?_
  intro i eq entry member
  have hit : Contracts.GuardedRead.address 0 (LibcScan.memchr (Pointer.take bytes 2) 7) = some 0 :=
    by decide +kernel
  rw [hit] at eq
  cases eq
  rw [changes] at member
  cases List.mem_singleton.mp member
  decide

theorem aliasRejected : ¬ client.Safe data original 0 bytes 2 3 := by
  intro ok
  unfold Pointer.Block.Safe Pointer.Block.final at ok
  rw [changes] at ok
  have bad := ok.2 rfl 1 (by decide +kernel)
  change some (9 : Int) = some 3 at bad
  contradiction

theorem nullRejected : ¬ client.Safe data original 0 (fun _ => 7) 1 7 := by
  intro ok
  have miss : index (fun _ => 7) 1 3 = none := by decide +kernel
  have enabled := ok.1
  simp only [client,usingProvider,Pointer.finish,Pointer.Block.outcome,outcome,request,id_eq,miss] at enabled

theorem rejectsEntry :
    ¬ (client.spec data original 0 bytes 2 3).requires () data :=
  fun pre => aliasRejected pre.2.2.2.2

/-- An alias is allowed when the selected consumer only tests for null.
The write still takes place and the old byte is no longer available. -/
theorem testOnly :
    let test : search.Block :=
      Pointer.finish (.save (query [Traversal.VoidPtr] 3 (by decide)) (.store update
        (.observe _ _ .isNull)))
    test.Safe data original 0 bytes 2 3 ∧
      test.final data original.id 0 bytes 2 3 original.id 1 = some 9 := by
  intro test
  have hit : index bytes 2 3 = some 1 := by decide +kernel
  have out : test.outcome bytes 2 3 = ⟨.isNull,[(1,9)],True⟩ := by
    simp only [test,Pointer.finish,Pointer.Block.outcome,outcome,query,request,id_eq,update,byteStore,store,hit]
    rfl
  unfold Pointer.Block.Safe Pointer.Block.final
  rw [out]
  exact ⟨⟨trivial,fun no => nomatch no⟩,rfl⟩

/-- A hit can be written twice before use. The history records both
stores even when the final byte is equal to the original one. -/
theorem restored :
    let test : search.Block :=
      Pointer.finish (.save (query [Traversal.VoidPtr] 3 (by decide)) (.store update
        (.store (byteStore [Traversal.VoidPtr,Traversal.VoidPtr,CUInt8Type] 3 (by decide))
          (.observe _ _ .readByte))))
    test.Safe data original 0 bytes 2 3 ∧
      test.outcome bytes 2 3 = ⟨.readByte,[(1,9),(1,3)],True⟩ := by
  intro test
  have hit : index bytes 2 3 = some 1 := by decide +kernel
  have out : test.outcome bytes 2 3 = ⟨.readByte,[(1,9),(1,3)],True⟩ := by
    simp only [test,Pointer.finish,Pointer.Block.outcome,outcome,query,request,id_eq,update,byteStore,store,hit]
    rfl
  refine ⟨?_,out⟩
  unfold Pointer.Block.Safe Pointer.Block.final
  rw [out]
  refine ⟨trivial,?_⟩
  intro _ i saved
  have atOne : Contracts.GuardedRead.address 0 (LibcScan.memchr (Pointer.take bytes 2) 3) =
      some 1 := by decide +kernel
  rw [atOne] at saved
  cases saved
  rfl

theorem observed :
    client.answer bytes 2 7 = 7 ∧ (client.outcome bytes 2 7).changes = [(1,9)] ∧
    client.final data original.id 0 bytes 2 7 original.id 1 = some 9 := by decide +kernel

theorem growth : JointComplexity.linearConstant client.body.work client.body.cells := by
  constructor
  · refine ⟨73,0,fun n _ => ?_⟩
    change client.body.work.val n ≤ 73 * max n 1
    rw [(measured n).1]
    omega
  · exact BigO.const_le_one _ (K := 11) (fun n => Nat.le_of_eq (measured n).2)

open Examples.CopyIndex (countLaw)

def prices (n : Nat) : SourceCharges ExactCount :=
  {loads with invoke := fun _ site => search.price site.slot n loads}

def limits (n cap : Nat) :=
  ((ScopedDraft.empty search.scope).requiring JointComplexity.linearConstant).limiting
    (prices n) countLaw ⟨cap⟩

private theorem reprice (n : Nat) (calls : List Type → CallSite → ExactCount) :
    LibcRegistry.body n {loads with invoke := calls} = LibcRegistry.body n loads :=
  LibcRegistry.reprice_activation _ rfl _ _ _ _

/-- The three searches each charge n loads. The writer charges the
assignment location and its reload. There are four dispatches and one
possible final byte read. -/
theorem priced (n : Nat) (calls : List Type → CallSite → ExactCount) :
    (client.body.usingProviders search.price n {loads with invoke := calls}).val = 3*n+7 := by
  let model := {loads with invoke := calls}
  let searchCost := 0 + (0 + (0 + ((LibcRegistry.body n model).val + 1)))
  change searchCost + (searchCost + (3 + (searchCost + 1))) + 0 = _
  unfold searchCost model
  rw [reprice n calls,LibcRegistry.body_loads]
  omega

def ctx (n : Nat) := limits n (3*n+7)

theorem ready : client.Prepared ctx := by
  refine ⟨⟨heap,data,3,original,0,2,bytes,7,valid,by decide,frontSlice,safe⟩,?_,?_,?_⟩
  · intro n
    apply client.body.paidOfWhole
    · exact fun w m bound => ⟨trivial,SourceRequirement.downward growth bound⟩
    · intro l r both
      have le : (l (prices n)).val + (r (prices n)).val ≤ 3*n+7 := both.1.2
      have left := Nat.le_trans (Nat.le_add_right _ _) le
      have right := Nat.le_trans (Nat.le_add_left _ _) le
      exact ⟨⟨⟨trivial,left⟩,⟨trivial,left⟩⟩,⟨⟨trivial,right⟩,⟨trivial,right⟩⟩⟩
    · have le := Nat.le_of_eq (priced n loads.invoke)
      exact ⟨⟨trivial,le⟩,⟨trivial,le⟩⟩
  · intro n
    have scan := Nat.le_of_eq (congrArg ExactCount.val (reprice n (prices n).invoke))
    exact ⟨⟨trivial,scan⟩,⟨trivial,scan⟩,⟨trivial,Nat.le_refl 2⟩,⟨trivial,scan⟩,trivial⟩
  · exact fun n => ⟨trivial,Nat.le_of_eq (priced n (prices n).invoke)⟩

theorem shortBudget (n : Nat) : ¬ client.body.Paid (limits n (3*n+6)) := by
  intro paid
  have le : (client.body.usingProviders search.price n loads).val ≤ 3*n+6 :=
    (client.body.accepted paid).2.2
  have actual : (client.body.usingProviders search.price n loads).val = 3*n+7 :=
    priced n loads.invoke
  omega

/-- Dropping just the writer activation fails its local coverage check
even with ample room in the outer budget. -/
theorem underquoted (n : Nat) :
    let low := {prices n with invoke := fun scope site =>
      if site.slot = writeSite.slot then ⟨1⟩ else (prices n).invoke scope site}
    let loose := (ScopedDraft.empty search.scope).limiting low countLaw ⟨3*n+100⟩
    ¬ client.checked.Covered loose n := by
  intro low loose covered
  have bad : 2 ≤ 1 := covered.2.1.2
  omega

theorem sourceRun :
    ∃ log, client.runs data original 0 bytes 2 7
      ⟨(),data,7,write data original ⟨1,by decide⟩ 9,log⟩ ∧
      log.changes = [(1,9)] ∧ log.reads = [0] := by
  have checked := client.source (xs := bytes) (n := 2) ready valid frontSlice
    (by decide : InRange .s32 7) safe
  obtain ⟨⟨⟨⟩,_,v,final,log⟩,run,_,rfl⟩ := checked.covers () data
    ⟨rfl,valid,by decide,frontSlice,safe⟩
  have post : v = client.answer bytes 2 7 ∧ final = client.final data original.id 0 bytes 2 7 :=
    checked.ensures _ run
  obtain ⟨rfl,rfl⟩ := post
  have hist := checked.history _ run
  have updated : client.final data original.id 0 bytes 2 7 =
      write data original ⟨1,by decide⟩ 9 := by
    unfold Pointer.Block.final
    rw [changes]
    rfl
  rw [observed.1,updated] at run
  refine ⟨log,run,hist.2.2.trans observed.2.1,hist.2.1.trans ?_⟩
  change (client.selected bytes 2 7).reads
    (Contracts.GuardedRead.address 0 (LibcScan.memchr (Pointer.take bytes 2) 7)) = [0]
  decide +kernel

def definition : CFunc.{0} := .withBinding client.body (.continued client ready)
def program := imports.addFunction definition
theorem found : programFindFunc program 3 = some definition := rfl

theorem registered : ProgramMeetsSpec program :=
  CProgram.appendBinding imported (.continued client ready) (by
    intro site member
    rw [inventory] at member
    simp only [List.mem_cons,List.not_mem_nil,or_false] at member
    rcases member with rfl | rfl | rfl | rfl <;> rfl)

theorem installed (n : Nat) :
    ((registered.prices loads n).invoke search.scope
      ⟨3,definition.signature,definition.declaredTime,definition.declaredMem⟩).val = 3*n+7 := by
  rw [registered.lookupPrice loads n found .binding]
  exact priced n loads.invoke

/-- The search slot still resolves. Substitution at the other slot is
independently checked, even if the caller is already assembled. -/
theorem wrongWriter {p : CProgram.{0}} {slot : Nat}
    (caller : programFindFunc p slot = some definition)
    (wrong : programFindFunc p 2 ≠ some writer) : ¬ ProgramMeetsSpec p := by
  intro ok
  exact wrong (ok.linked _ (List.mem_of_getElem? caller) writeSite (by
    change writeSite ∈ client.body.calls
    rw [inventory]
    simp))

end Tests.EffectfulComposition
