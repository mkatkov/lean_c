import Tests.TestLibcWalk

/-!
From the exact emitted bytes to the recovered public function. The
source traversal supplies the visit order for both implementations.
The return contract is shared, the transition and frame counts differ.
-/
namespace Tests.LibcReplay
open LeanC LeanC.BoundedScan LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.Native LeanC.Native.Heap LeanC.Native.Aggregate LeanC.Native.Parameters
open LeanC.Native.Resource Tests.LibcLocals Tests.LibcReader Tests.LibcRecovery Tests.LibcWalk
open LeanC.LibcScan LeanC.LibcDifference
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open Copy (Runs)

variable {n start off : Nat} {h : CHeap scalarTarget} {count count' c : Int}
    {ids : Blocks} {m : mem} {ge : genv} {fn : function} {tr : List Nat}

open LeanC.LibcFunction in
private theorem search (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (xs : Bytes n)
    (fits : start+n ≤ count.toNat) (ok : LibcMemchr.domain c xs)
    (world : Realizes h ids m) (agree : Agrees h (LibcBuffer.contents ref xs start) ids m) :
    Probe ge fn (bindings (ids ref.id) start ok.1 ok.2.1) m cursorId searchProbe
      LibcRecoveredProbe.found 3 (matchByte xs c)
      (fun j _ => ptrValue LibcBuffer.byte (ids ref.id) (start+j.val)) tr := by
  intro e le now live j _ hj idx
  obtain ⟨test,hit⟩ := LibcRecoveredProbe.search_exact ref xs fits ok.2.2 ok.1 world agree
    live.active (live.held _ (.head _)) (live.held _ (.tail _ (.head _))) j le (idx.read ge le)
  refine ⟨now,live,idx,fun _ _ => hit,?_⟩
  intro xi k d t rest
  apply Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same now)
  apply Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same now)
  have branch := test.step_if rfl (truthInt_range _) xi fn (exitAt LibcRecoveredProbe.found) .Sskip k
  cases eq : (matchByte xs c j).isSome <;> rw [eq] at branch rest <;>
    exact Runs.next branch (Extra.same now) rest

variable {w : Contents} {xs ys : Bytes n} {a : CDynamicMemoryBlock h ⟨byte,count⟩}
    {b : CDynamicMemoryBlock h ⟨byte,count'⟩}

open LeanC.LibcMemcmp in
private def pair (x y : block) (start off : Nat) (fits : InRange .u64 n) : List Binding :=
  [.address leftId .Tvoid x (sizeWord start),.address rightId .Tvoid y (sizeWord off),
    word extentId n fits]

open LeanC.LibcMemcmp in
private theorem compare (ok : ValidContents h w)
    (sa : Slice w a start xs) (sb : Slice w b off ys)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (slot : (savedId,intType .s32) ∈ fn.fn_vars) :
    Probe ge fn (pair (ids a.id) (ids b.id) start off sa.length) m cursorId compareProbe
      LibcRecovery.saved 8 (difference xs ys) (fun _ d => intValue .s32 d) tr := by
  intro e le now live j _ hj idx
  obtain ⟨range,read⟩ := LibcRecoveredProbe.delta_exact ok sa sb world agree live.active
    (live.held _ (.head _)) (live.held _ (.tail _ (.head _))) j le (idx.read ge le)
  let dst := Binding.mk savedId (.integer (.fixed .s32)) (xs j - ys j) range
  obtain ⟨mid,valid,held,other,store⟩ := live.store dst slot read rfl
  have get : ExactValue ge e le mid LibcRecovery.saved (intValue .s32 (xs j - ys j)) :=
    held.read ge le
  refine ⟨mid,valid,other _ (by decide : cursorId ≠ savedId) idx,?_,?_⟩
  · intro d eq
    simp only [difference] at eq
    split at eq
    · contradiction
    cases eq
    exact get
  · intro xi k d t rest
    apply Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same now)
    apply store
    apply Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same mid)
    apply Runs.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) (Extra.same mid)
    apply Runs.next (Main.resume_sequence _ _ _ _ _ _ _ _) (Extra.same mid)
    have branch := get.step_if rfl range xi fn (exitAt LibcRecovery.saved) .Sskip k
    by_cases z : xs j - ys j = 0 <;> simp only [difference,z,ne_eq,not_true_eq_false,
      not_false_eq_true,ite_false,ite_true,Option.isSome_none,Option.isSome_some,
      Bool.false_eq_true] at branch rest <;> exact Runs.next branch (Extra.same mid) rest

/-- An input-specific threshold and a sufficient bound that depends on
the length alone. Both use the original standard Clight resource rules. -/
def Checked (exports : String → Option ident) (names : Char → Option ident)
    (fresh : SimplExpr.FreshIdentContext) (input : ByteArray) (key : ident)
    (qs : List Bool) (ty : Ctypes.type) (args : List val) (m : mem) (v : val)
    (n exactSteps slope bytes : Nat) :=
  ∃ f p g, LibcReader.read exports names input = some (key,qs,f) ∧
    SimplExpr.transl_program fresh (unitOf key f) = .OK p ∧
    checkedImport p key ty = some g ∧
    Execution (globalenv p) g args v m exactSteps bytes ∧
    (∀ xi time peak kept, Returns standard (costs time peak kept) n xi
      (globalenv p) (.Internal g) args m (readOnlyResult v m) ↔
        exactSteps ≤ time.val n ∧ bytes ≤ peak.val n) ∧
    ∀ xi, Returns standard (costs ⟨fun k => 18+slope*k⟩ ⟨fun _ => bytes⟩ CResource.zero)
      n xi (globalenv p) (.Internal g) args m (readOnlyResult v m)

private theorem replay {exports names fresh input original key qs before after ty}
    {i len : ident} {ps : List Binding} {miss hit : expr} {inspect : statement}
    {α : Type} {p : Fin n → Option α} {r : Option (Fin n × α)}
    {price : Nat} {value : Fin n → α → val}
    (image : Recovered exports names fresh input original key qs fn before after)
    (shape : bodyOf exports names fresh input = some (ty,firstTest i len miss inspect (advance i)))
    (v : Visits p 0 r tr) (fits : InRange .u64 n)
    (params : fn.fn_params = formals ps)
    (unique : ((formals ps ++ fn.fn_temps).map Prod.fst).Nodup)
    (extent : word len n fits ∈ ps) (slot : (i,intType .u64) ∈ fn.fn_temps)
    (probe : ∀ ge g, g.fn_vars = fn.fn_temps → Probe ge g ps m i inspect hit price p value tr)
    (answer : val)
    (success : ∀ a b, r = some (a,b) → value a b = answer)
    (failure : r = none → ∀ ge e le m, ExactValue ge e le m miss answer)
    (cast : ∀ m, Cop.sem_cast answer (typeof (if r.isSome then hit else miss)) ty m = some answer) :
    Checked exports names fresh input key qs (type_of_function fn) (actuals ps) m answer n
      (steps price r) (15+price) after := by
  obtain ⟨f,prog,g,readFile,translated,found,formalsEq,vars,eq,body,size⟩ := image_body image shape
  have run := execute v fits body (formalsEq.trans params) (by rw [vars]; exact unique)
    extent (by rw [vars]; exact slot) (probe (globalenv prog) g vars) answer
    success (fun h => failure h _) (by rw [eq]; exact cast)
  rw [size] at run
  exact ⟨_,_,_,readFile,translated,found,run,fun xi => run.budget_iff size xi n,
    fun xi => (run.budget_iff size xi n _ _ _).mpr ⟨steps_le price r,Nat.le_refl _⟩⟩

open LeanC.LibcFunction in
theorem memchr {ctx : Nat → ScopedDraft LibcMemchr.slots}
    (d : {p : program // Implements ctx p}) (fresh : SimplExpr.FreshIdentContext)
    (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (xs : Bytes n)
    (fits : start+n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i)) (arg : InRange .s32 c)
    (world : Realizes h ids m) (agree : Agrees h (LibcBuffer.contents ref xs start) ids m) :
    Implements ctx d.val ∧ Checked searchSymbol searchNames fresh (LibcBytes.bytes d)
      symbol [true,false,false] prototype (arguments (ids ref.id) start n c) m
      (LibcBuffer.address (ids ref.id) start (LibcScan.memchr xs c)) n
      (steps 3 (scan (matchByte xs c) 0)) 18 28 := by
  obtain ⟨ok,_,v⟩ := LibcFunction.visits ref xs d.property.admitted fits range arg
  have image := LibcReader.memchr d fresh
  refine ⟨image.1,replay (ps := bindings (ids ref.id) start ok.1 ok.2.1)
    image.2 (search_body d fresh) v ok.2.1 rfl ?_ (.tail _ (.tail _ (.head _))) (.head _)
    (fun _ _ _ => search ref xs fits ok world agree) _ ?_ ?_ ?_⟩
  · change [baseId,needleId,extentId,cursorId].Nodup
    decide
  · intro j _ eq
    rw [LibcScan.memchr,eq]
    rfl
  · intro eq ge e le mem
    rw [LibcScan.memchr,eq]
    exact Scan.null_exact
  · intro mem
    unfold LibcScan.memchr
    cases scan (matchByte xs c) 0 <;> rfl

open LeanC.LibcMemcmp in
theorem memcmp {ctx : Nat → ScopedDraft LibcLimits.pairSlots}
    (d : {p : program // Implements ctx p}) (fresh : SimplExpr.FreshIdentContext)
    (ok : ValidContents h w) (sa : Slice w a start xs) (sb : Slice w b off ys)
    (world : Realizes h ids m) (agree : Agrees h w ids m) :
    Implements ctx d.val ∧ Checked compareSymbol compareNames fresh (LibcMemcmpBytes.bytes d)
      symbol [true,true,false] prototype (arguments (ids a.id) (ids b.id) start off n) m
      (intValue .s32 (LibcScan.memcmp xs ys)) n (steps 8 (scan (difference xs ys) 0)) 23 36 := by
  obtain ⟨r,_,v,_,_⟩ := LibcDifference.visits ok sa sb d.property.admitted
  have image := LibcReader.memcmp d fresh
  rw [← v.spec.1]
  refine ⟨image.1,replay (ps := pair (ids a.id) (ids b.id) start off sa.length)
    image.2 (compare_body d fresh) v sa.length rfl ?_ (.tail _ (.tail _ (.head _))) (.head _)
    (fun _ _ vars => compare ok sa sb world agree (by rw [vars]; exact .tail _ (.head _)))
    _ ?_ ?_ ?_⟩
  · change [leftId,rightId,extentId,cursorId,savedId].Nodup
    decide
  · intro j x eq
    rw [LibcScan.memcmp,← v.spec.1,eq]
    rfl
  · intro eq ge e le mem
    rw [LibcScan.memcmp,← v.spec.1,eq]
    exact cast_exact _ (integerLiteral_exact .u64 0) rfl
  · intro mem
    split <;> rfl

end Tests.LibcReplay
