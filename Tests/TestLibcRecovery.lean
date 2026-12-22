import Tests.TestLibcReader
import Tests.TestLibcRecoveredProbe
import LeanC.Native.FrameExact

/-!
Do the recovered files implement the zero-length path with the original
budget? Check the actual translated loop guard and the return, leaving
the positive-length branch and increment entirely arbitrary.
-/
namespace Tests.LibcRecovery
open LeanC LeanC.Native LeanC.Native.Heap LeanC.Native.Aggregate LeanC.Native.Parameters
open LeanC.Native.Resource LeanC.Clight.IntegerModel
open Tests.LibcReader Tests.LibcLocals
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Observe the body of exactly the translated public definition. -/
def bodyOf (exports : String → Option ident) (names : Char → Option ident)
    (fresh : SimplExpr.FreshIdentContext) (input : ByteArray) :=
  LibcReader.observe exports names fresh input fun _ _ _ _ _ g => (g.fn_return,g.fn_body)

def local64 (id : ident) := localPlace id (intType .u64)
def test (i n : ident) :=
  expr.Ebinop .Olt (local64 i) (local64 n) (intType .s32)

def wrapped (s : statement) := statement.Ssequence .Sskip s

def iteration (i n : ident) (ret : expr) (probe advance : statement) :=
  statement.Ssequence (wrapped .Sskip)
    (.Ssequence (wrapped (.Sifthenelse (test i n) probe (wrapped (.Sreturn (some ret))))) advance)

/-- A pattern for the existing Clight tree. Neither of the unknown
statements executes if the extent is zero. -/
def firstTest (i n : ident) (ret : expr) (probe advance : statement) :=
  statement.Ssequence (wrapped (.Sassign (local64 i) (integerLiteral .u64 0)))
    (.Sloop (iteration i n ret probe advance) .Sskip)

def advance (i : ident) := wrapped (.Sassign (local64 i)
  (.Ebinop .Oadd (local64 i) (integerLiteral .u64 1) (intType .u64)))

def exitAt (x : expr) := wrapped (.Sreturn (some x))

def searchProbe := wrapped (.Sifthenelse LibcRecoveredProbe.search
  (exitAt LibcRecoveredProbe.found) .Sskip)

def saved := localPlace LibcMemcmp.savedId (intType .s32)
def compareProbe := statement.Ssequence (wrapped (.Sassign saved LibcRecoveredProbe.delta))
  (wrapped (.Sifthenelse saved (exitAt saved) .Sskip))

open LeanC.LibcFunction in
set_option maxRecDepth 7000 in
theorem search_body {ctx : Nat → ScopedDraft LibcMemchr.slots}
    (d : {p : program // Implements ctx p}) (fresh : SimplExpr.FreshIdentContext) :
    bodyOf searchSymbol searchNames fresh (LibcBytes.bytes d) =
      some (voidPtr,firstTest cursorId extentId Scan.nullPtr searchProbe (advance cursorId)) := by
  have eq : d = deliver d.property.admitted := Subtype.ext d.property.exactCode
  rw [eq]
  simp only [bodyOf,LibcReader.observe,LibcReader.read,LibcBytes.bytes,utf]
  rfl

def zero := intCastCode .s32 (integerLiteral .u64 0)
open LeanC.LibcMemcmp in
set_option maxRecDepth 7000 in
theorem compare_body {ctx : Nat → ScopedDraft LibcLimits.pairSlots}
    (d : {p : program // Implements ctx p}) (fresh : SimplExpr.FreshIdentContext) :
    bodyOf compareSymbol compareNames fresh (LibcMemcmpBytes.bytes d) =
      some (intType .s32,firstTest cursorId extentId zero compareProbe (advance cursorId)) := by
  have eq : d = deliver d.property.admitted := Subtype.ext d.property.exactCode
  rw [eq]
  simp only [bodyOf,LibcReader.observe,LibcReader.read,LibcMemcmpBytes.bytes,utf]
  rfl

private def localZero (i : ident) : Binding :=
  .mk i (.integer (.fixed .u64)) 0 (by change InRange .u64 0; decide)

private theorem false_guard {ge : genv} {e : env} {m : mem} {i n : ident}
    (cursor : Resident e m (localZero i)) (extent : Resident e m (localZero n)) (le : temp_env) :
    ExactValue ge e le m (test i n) (intValue .s32 0) := by
  have z : InRange .u64 0 := by decide
  exact binary_exact _ (cursor.read ge le) (extent.read ge le)
    (comparison_correct ge.genv_cenv m .lessThan rfl z z)

/-- All steps from entry to the return expression, including the two
skip statements introduced for the omitted for-condition. -/
private theorem exhaust {i n : ident} {e : env} {fn : function} {ge : genv}
    {initial m : mem} {decls : List (ident × Ctypes.type)}
    {ret : expr} {probe advance : statement}
    (body : fn.fn_body = firstTest i n ret probe advance)
    (active : Active ge decls initial e m) (extent : Resident e m (localZero n))
    (slot : (i,intType .u64) ∈ decls) (different : n ≠ i)
    (xi : ExternalCalls) (k : cont) :
    let le := create_undef_temps fn.fn_temps
    ∃ updated k', Active ge decls initial e updated ∧ call_cont k' = call_cont k ∧
      Copy.Runs xi ge 16
        (.State fn fn.fn_body k e le m)
        (.State fn (.Sreturn (some ret)) k' e le updated) := by
  intro le
  obtain ⟨updated,live,space,held,other,store⟩ := active.assign (localZero i) slot
    (integerLiteral_exact (le := le) .u64 0) rfl
  have cond := false_guard (ge := ge) held (other (localZero n) different extent) le
  let inner := statement.Ssequence (.Ssequence .Sskip .Sskip)
    (.Ssequence (.Ssequence .Sskip (.Sifthenelse (test i n) probe
      (.Ssequence .Sskip (.Sreturn (some ret))))) advance)
  refine ⟨updated,.Kseq advance (.Kloop1 inner .Sskip k),live,rfl,?_⟩
  rw [body]
  unfold firstTest
  apply Copy.Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same m)
  apply Copy.Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same m)
  apply Copy.Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same m)
  apply Copy.Runs.next (store _ _ _) space
  apply Copy.Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same updated)
  apply Copy.Runs.next (Copy.enter _ _ _ _ _ _ _ _ _) (Extra.same updated)
  apply Copy.Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same updated)
  apply Copy.Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same updated)
  apply Copy.Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same updated)
  apply Copy.Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same updated)
  apply Copy.Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same updated)
  apply Copy.Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same updated)
  apply Copy.Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same updated)
  apply Copy.Runs.next (cond.step_if rfl (by decide) _ _ _ _ _) (Extra.same updated)
  apply Copy.Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same updated)
  apply Copy.Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same updated)
  exact .done

def Execution (ge : genv) (fn : function) (args : List val) (v : val) (m : mem) (steps peak : Nat) :=
  ∀ (xi : ExternalCalls) (k : cont), call_cont k = k →
    let entry := state.Callstate (.Internal fn) args k m
    Total xi ge entry (fun xs last => ∃ after,
      last = .Returnstate v k after ∧ events xs = E0 ∧ xs.length = steps ∧
      Budget entry xs last steps peak 0 ∧
      Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after)

def EmptyRun (ge : genv) (fn : function) (args : List val) (v : val) (peak : Nat) :=
  ∀ m, Execution ge fn args v m 18 peak

private theorem empty_run {ge : genv} {fn : function} {ps : List Binding} {i n : ident}
    {probe advance : statement} {ret : expr} {v : val}
    (body : fn.fn_body = firstTest i n ret probe advance)
    (params : fn.fn_params = formals ps)
    (unique : ((formals ps ++ fn.fn_vars).map Prod.fst).Nodup)
    (extent : localZero n ∈ ps) (cursor : (i,intType .u64) ∈ fn.fn_vars) (different : n ≠ i)
    (value : ∀ e le m, ExactValue ge e le m ret v)
    (cast : ∀ m, Cop.sem_cast v (typeof ret) fn.fn_return m = some v) :
    EmptyRun ge fn (actuals ps) v (frameBytes ge (fn.fn_params ++ fn.fn_vars)) := by
  intro initial xi k resume
  obtain ⟨e,m,active,held,entry⟩ := LibcLocals.enter ge initial fn ps params unique
  obtain ⟨updated,k',final,back,steps⟩ := exhaust body active (held _ extent)
    (List.mem_append_right _ cursor) different xi k
  obtain ⟨after,free,freed,same⟩ := final.release
  have run := returnAfterUpdates (entry xi k) active.peak free freed same steps
    (back.trans resume) (value _ _ _) (cast _)
  rw [params]
  exact run.weaken fun _ _ h => ⟨after,h⟩

/-- Two total proofs up to terminal states share a complete history.
This does not assume determinism of external calls. -/
private theorem common {xi : ExternalCalls} {ge : genv} {s : state}
    {P Q : History → state → Prop} (a : Total xi ge s P) (b : Total xi ge s Q)
    (p : ∀ xs t, P xs t → ∀ tr u, ¬ step1 xi ge t tr u)
    (q : ∀ xs t, Q xs t → ∀ tr u, ¬ step1 xi ge t tr u) :
    ∃ xs t, P xs t ∧ Q xs t := by
  induction a generalizing Q with
  | done h =>
    cases b with
    | done k => exact ⟨_,_,h,k⟩
    | step move =>
      obtain ⟨tr,t,run⟩ := move
      exact (p _ _ h tr t run).elim
  | step move _ ih =>
    obtain ⟨tr,t,run⟩ := move
    cases b with
    | done k => exact (q _ _ k tr t run).elim
    | step _ next =>
      obtain ⟨xs,u,px,qx⟩ := ih tr t run (next tr t run)
        (fun _ _ h => p _ _ h) (fun _ _ h => q _ _ h)
      exact ⟨_,u,px,qx⟩

theorem Execution.time_le {ge : genv} {fn : function} {args : List val} {v : val} {bytes steps n : Nat}
    {xi : ExternalCalls} {m : mem} {time : StepCost} {peak kept : CellCost} {post : ReturnPost}
    (run : Execution ge fn args v m steps bytes)
    (paid : Returns standard (costs time peak kept) n xi ge (.Internal fn) args m post) :
    steps ≤ time.val n := by
  have terminal (out : val) (after : mem) (tr) (next) :
      ¬ step1 xi ge (.Returnstate out .Kstop after) tr next := by
    intro step
    cases step
  obtain ⟨xs,t,⟨_,_,_,len,_⟩,_,bound⟩ := common (run xi .Kstop rfl) (paid .Kstop rfl)
    (by rintro _ _ ⟨_,rfl,_⟩; exact terminal _ _)
    (by rintro _ _ ⟨⟨_,_,rfl,_⟩,_⟩; exact terminal _ _)
  exact len ▸ (standard_iff.mp bound).time

/-- Arbitrarily increasing the byte allowance cannot restore a
seven-transition proof for the zero-length invocation. -/
theorem EmptyRun.time_le {ge : genv} {fn : function} {args : List val} {v : val} {bytes : Nat}
    {xi : ExternalCalls} {m : mem} {time : StepCost} {peak kept : CellCost} {post : ReturnPost}
    (run : EmptyRun ge fn args v bytes)
    (paid : Returns standard (costs time peak kept) 0 xi ge (.Internal fn) args m post) :
    18 ≤ time.val 0 := by
  exact (run m).time_le paid

def readOnlyResult (v : val) (m : mem) : ReturnPost := fun tr out after =>
  tr = E0 ∧ out = v ∧ Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after

/-- Exact threshold for the existing Clight return contract. -/
theorem Execution.budget_iff {ge : genv} {fn : function} {args : List val} {v : val} {m : mem} {steps bytes : Nat}
    (run : Execution ge fn args v m steps bytes)
    (size : frameBytes ge (fn.fn_params ++ fn.fn_vars) = bytes)
    (xi : ExternalCalls) (n : Nat) (time : StepCost) (peak kept : CellCost) :
    Returns standard (costs time peak kept) n xi ge
      (.Internal fn) args m (readOnlyResult v m) ↔ steps ≤ time.val n ∧ bytes ≤ peak.val n := by
  constructor
  · intro paid
    exact ⟨run.time_le paid,size ▸ paid.frame_le⟩
  · rintro ⟨steps,space⟩ k resume
    apply Total.weaken (run xi k resume)
    rintro _ _ ⟨after,eq,silent,_,ok,same⟩
    exact ⟨⟨_,_,eq,silent,rfl,same⟩,standard_iff.mpr (ok.relax steps space (Nat.zero_le _))⟩

theorem EmptyRun.budget_iff {ge : genv} {fn : function} {args : List val} {v : val} {bytes : Nat}
    (run : EmptyRun ge fn args v bytes)
    (size : frameBytes ge (fn.fn_params ++ fn.fn_vars) = bytes)
    (xi : ExternalCalls) (m : mem) (time peak : Nat) :
    Returns standard (costs ⟨fun _ => time⟩ ⟨fun _ => peak⟩ CResource.zero) 0 xi ge
      (.Internal fn) args m (readOnlyResult v m) ↔ 18 ≤ time ∧ bytes ≤ peak := by
  exact (run m).budget_iff size xi 0 ⟨fun _ => time⟩ ⟨fun _ => peak⟩ CResource.zero

/-- Public import, execution and both necessary and sufficient bounds
refer to the very same translated definition. The original frame is
too small for any result specification at any length. -/
def CheckedExit (exports : String → Option ident) (names : Char → Option ident)
    (fresh : SimplExpr.FreshIdentContext) (input : ByteArray) (key : ident)
    (qs : List Bool) (ty : Ctypes.type) (args : List val) (v : val) (bytes : Nat) :=
  ∃ f p fn, LibcReader.read exports names input = some (key,qs,f) ∧
    SimplExpr.transl_program fresh (unitOf key f) = .OK p ∧
    checkedImport p key ty = some fn ∧
    EmptyRun (globalenv p) fn args v bytes ∧
    (∀ xi m time peak,
      Returns standard (costs ⟨fun _ => time⟩ ⟨fun _ => peak⟩ CResource.zero) 0 xi
        (globalenv p) (.Internal fn) args m (readOnlyResult v m) ↔ 18 ≤ time ∧ bytes ≤ peak) ∧
    ∀ {n xi other m post} {time : StepCost} {peak kept : CellCost},
      Returns standard (costs time peak kept) n xi (globalenv p) (.Internal fn) other m post →
        bytes ≤ peak.val n

theorem image_body {exports names fresh input original key qs fn before after ty code}
    (image : Recovered exports names fresh input original key qs fn before after)
    (shape : bodyOf exports names fresh input = some (ty,code)) :
    ∃ f p g, LibcReader.read exports names input = some (key,qs,f) ∧
      SimplExpr.transl_program fresh (unitOf key f) = .OK p ∧
      checkedImport p key (type_of_function fn) = some g ∧ g.fn_params = fn.fn_params ∧
      g.fn_vars = fn.fn_temps ∧ g.fn_return = ty ∧ g.fn_body = code ∧
      frameBytes (globalenv p) (g.fn_params ++ g.fn_vars) = after := by
  obtain ⟨f,p,g,readFile,originalImport,translated,defs,found,formalsEq,vars,_,sizes,_⟩ := image
  simp only [bodyOf,LibcReader.observe,readFile] at shape
  simp only [pure,Bind.bind,Option.bind_some] at shape
  erw [translated] at shape
  simp only [defs,Option.some.injEq,Prod.mk.injEq] at shape
  obtain ⟨eq,body⟩ := shape
  have sig : type_of_function fn = Csyntax.type_of_function f :=
    (checkedImport_map_iff.mp originalImport).2.2
  exact ⟨f,p,g,readFile,translated,sig.symm ▸ found,formalsEq,vars,eq,body,(sizes _).1⟩

private theorem replay {exports names fresh input original key qs fn before after}
    {i n : ident} {ps : List Binding} {ty : Ctypes.type} {ret : expr} {v : val}
    (image : Recovered exports names fresh input original key qs fn before after)
    (parsed : ∃ probe advance, bodyOf exports names fresh input =
      some (ty,firstTest i n ret probe advance))
    (params : fn.fn_params = formals ps)
    (unique : ((formals ps ++ fn.fn_temps).map Prod.fst).Nodup)
    (extent : localZero n ∈ ps) (cursor : (i,intType .u64) ∈ fn.fn_temps) (different : n ≠ i)
    (value : ∀ ge e le m, ExactValue ge e le m ret v)
    (cast : ∀ m, Cop.sem_cast v (typeof ret) ty m = some v) :
    CheckedExit exports names fresh input key qs (type_of_function fn) (actuals ps) v after := by
  obtain ⟨probe,advance,shape⟩ := parsed
  obtain ⟨f,p,g,readFile,translated,found,formalsEq,vars,eq,body,size⟩ := image_body image shape
  have run := empty_run (ge := globalenv p) body (formalsEq.trans params)
    (by rw [vars]; exact unique) extent (by rw [vars]; exact cursor) different (value _)
    (by rw [eq]; exact cast)
  rw [size] at run
  refine ⟨f,p,g,readFile,translated,found,run,run.budget_iff size,?_⟩
  intro _ _ _ _ _ _ _ _ paid
  rw [← size]
  exact paid.frame_le

open LeanC.LibcFunction in
theorem memchr {ctx : Nat → ScopedDraft LibcMemchr.slots}
    (d : {p : program // Implements ctx p}) (fresh : SimplExpr.FreshIdentContext)
    (b : block) (start : Nat) {c : Int} (arg : InRange .s32 c) :
    Implements ctx d.val ∧ CheckedExit searchSymbol searchNames fresh (LibcBytes.bytes d)
      symbol [true,false,false] prototype (arguments b start 0 c) Vnullptr 28 := by
  have h := LibcReader.memchr d fresh
  refine ⟨h.1,replay (ps := bindings b start (n := 0) arg (by decide)) h.2
    ⟨_,_,search_body d fresh⟩ rfl ?_ (.tail _ (.tail _ (.head _))) (.head _) (fun h => (by decide : (2 : Nat) ≠ 3) (tempId_injective h))
    (fun _ _ _ _ => Scan.null_exact) (fun _ => rfl)⟩
  change [baseId,needleId,extentId,cursorId].Nodup
  decide

open LeanC.LibcMemcmp in
theorem memcmp {ctx : Nat → ScopedDraft LibcLimits.pairSlots}
    (d : {p : program // Implements ctx p}) (fresh : SimplExpr.FreshIdentContext)
    (a b : block) (start off : Nat) :
    Implements ctx d.val ∧ CheckedExit compareSymbol compareNames fresh (LibcMemcmpBytes.bytes d)
      symbol [true,true,false] prototype (arguments a b start off 0) (intValue .s32 0) 36 := by
  have h := LibcReader.memcmp d fresh
  let ps := [Binding.address leftId .Tvoid a (sizeWord start),
    Binding.address rightId .Tvoid b (sizeWord off),localZero extentId]
  refine ⟨h.1,replay (ps := ps) h.2 ⟨_,_,compare_body d fresh⟩ rfl ?_
    (.tail _ (.tail _ (.head _))) (.head _) (fun h => (by decide : (2 : Nat) ≠ 3) (tempId_injective h))
    (fun _ _ _ _ => cast_exact _ (integerLiteral_exact .u64 0) rfl) (fun _ => rfl)⟩
  change [leftId,rightId,extentId,cursorId,savedId].Nodup
  decide

end Tests.LibcRecovery
