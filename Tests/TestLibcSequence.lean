import Tests.TestLibcRegisterCount

/-!
Does the second invocation see the updated count, and is the first
answer still usable after the second return? Both calls target the same
linked memchr. The caller increases a runtime length by one, so there
is a single statement for all lengths, including an empty first slice.
-/
namespace Tests.LibcSequence
open LeanC LeanC.Clight LeanC.Clight.IntegerModel
open Tests.LibcScan Tests.LibcRegister Tests.LibcLimits
open Examples.CopyIndex (countLaw)

abbrev lengthArg := LibcPrice.lengthTerm compareLib
def increment := IntegerTerm.ring .sumOp .u64 rfl lengthArg (.literal .u64 1 (by decide))

variable {n : Nat}

theorem increment_value {env : IntegerBindings} (initial : LibcPrice.count compareLib env n)
    (fits : InRange .u64 (n+1 : Nat)) :
    increment.Evaluates env (n+1 : Nat) := by
  have one : InRange .u64 1 := by decide
  refine .ring _ _ initial.2 (.literal _ _ one) ?_
  rw [ringAt,convert_preserves (show InRange .u64 n from initial.2.range),convert_preserves one]
  change some (convertInt .u64 ((n : Int)+1)) = _
  rw [← Int.natCast_succ,convert_preserves fits]

private theorem charged (k : Nat) :
    (searchCall.usage k).Fits (8 + 10*k) 4 ∧
    (LibcPrice.paths compareLib k).Fits ⟨k+1⟩ := by
  have paid := (ScopedDraft.standardAdmits_iff ..).mp (searchPaid k).1.accepted
  refine ⟨(searchCall.usage_fits k).relax paid.2.1 paid.2.2,?_⟩
  unfold LibcPrice.paths
  apply CExpr.Paths.Fits.weaken (CExpr.operationPaths_fits ..)
  change (LibcPrice.cost compareLib k loads).val ≤ k+1
  rw [LibcPrice.cost_value]
  exact Nat.le_refl _

/-- Standard assignment charges include locating the count, reading
it, addition and write. Integer literals cost zero. The additional
model charges only the byte probes and dispatches. The caller's existing registers
are outside the scratch-cell bound. -/
theorem source_cost (n : Nat) :
    ((searchCall.usage n).seq ((lengthArg.expr.assignment increment.expr n).seq
      (searchCall.usage (n+1)))).Fits (20 + 10*(n+(n+1))) 4 ∧
    (CResource.seqCombine (LibcPrice.paths compareLib n) (CResource.seqCombine
      (CExpr.operationPaths countLaw loads lengthArg.expr (storeRhs increment.expr))
      (LibcPrice.paths compareLib (n+1)))).Fits ⟨n+(n+1)+2⟩ := by
  have update : (lengthArg.expr.assignment increment.expr n).Fits 4 0 :=
    lengthArg.expr.assignment_fits increment.expr n
  have extra : (CExpr.operationPaths countLaw loads lengthArg.expr (storeRhs increment.expr)).Fits
      ⟨0⟩ := CExpr.operationPaths_fits ..
  obtain ⟨a,x⟩ := charged n
  obtain ⟨b,y⟩ := charged (n+1)
  refine ⟨(a.seq (update.seq b)).relax (by omega) (by decide), (x.seq (extra.seq y)).weaken ?_⟩
  change (n+1)+(0+(n+1+1)) ≤ n+(n+1)+2
  omega

open LeanC.Native LeanC.Native.Aggregate LeanC.Native.Heap LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {start : Nat} {h : CHeap scalarTarget} {count : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩} {xs : Bytes (n+1)}
    {ids : Blocks} {m : mem} {e : env} {le : temp_env}

def shorter (xs : Bytes (n+1)) : Bytes n := fun i => xs i.castSucc

theorem restrict (agree : Agrees h (LibcBuffer.contents ref xs start) ids m) :
    Agrees h (LibcBuffer.contents ref (shorter xs) start) ids m := by
  intro d k other j z entry
  apply agree other j
  unfold LibcBuffer.contents at entry ⊢
  split at entry
  · rename_i p
    rw [dite_eq_left (show other.id = ref.id ∧ start ≤ j.val ∧ j.val - start < n+1 from
      ⟨p.1,p.2.1,Nat.lt_succ_of_lt p.2.2⟩)]
    exact entry
  · contradiction

def invokeCode (slot : Nat) :=
  callCode (some (tempId slot)) (key searchSite) (LibcFunction.params.map Prod.snd) voidPtr
    (LibcRegistry.args compareLib)

def update := statement.Sset (tempId countSlot) (lowerInteger increment.tree)

def code := statement.Ssequence (invokeCode 5) (.Ssequence update (invokeCode 6))

def callBound (k : Nat) := costs ⟨fun _ => 1 + ((6*k+7)+1)⟩ ⟨fun _ => 20⟩ CResource.zero

/-- The sequencing rule needs a common size. Specialize the existing
standard bounds at each call's own count. -/
private theorem atCount {k : Nat} {xi ge caller cont e le m code post}
    (run : Resource.Executes standard (invocationCost standard pureCosts LibcClient.calleeCost)
      k xi ge caller cont e le m code post) :
    Resource.Executes standard (callBound k) n xi ge caller cont e le m code post :=
  Total.weaken run fun _ _ h => ⟨h.1,h.2⟩

private theorem updated {needle : Int} {b} {v : val}
    (held : LibcRegistry.saved le (LibcRegistry.vars compareLib)
      (LibcFunction.arguments b start n needle)) :
    LibcRegistry.saved
      (PTree.set (tempId countSlot) (intValue .u64 (n+1 : Nat)) (PTree.set (tempId 5) v le))
      (LibcRegistry.vars compareLib) (LibcFunction.arguments b start (n+1) needle) := by
  refine ⟨?_,?_,PTree.gss _ _ _,trivial⟩
  · erw [PTree.gso _ _ (show tempId 2 ≠ tempId countSlot by decide),
      PTree.gso _ _ (show tempId 2 ≠ tempId 5 by decide)]
    exact held.1
  · erw [PTree.gso _ _ (show tempId 3 ≠ tempId countSlot by decide),
      PTree.gso _ _ (show tempId 3 ≠ tempId 5 by decide)]
    exact held.2.1

private theorem preserved {v : val}
    (fits : InRange .u64 n) (held : PTree.get (tempId countSlot) le = some (intValue .u64 n)) :
    IntegerMatches (observeLength le countSlot) (PTree.set (tempId 5) v le) := by
  rw [observeLength_eq fits held]
  intro i k x eq
  dsimp only at eq
  split at eq
  · rename_i same
    subst i
    cases eq
    erw [PTree.gso _ _ (show tempId countSlot ≠ tempId 5 by decide)]
    exact held
  · contradiction

/-- The caller can use each temporary as an operand in the *same*
final state. On a hit the returned pointer still supports a load there. -/
def answer (ge : genv) (e : env) (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    {k : Nat} (bytes : Bytes k) (ids : Blocks) (start : Nat) (needle : Int)
    (m : mem) (slot : Nat) : Post := fun tr out after =>
  ∃ v, ExactValue ge e out after (.Etempvar (tempId slot) voidPtr) v ∧
    LibcClient.result ref bytes ids start needle m tr v after

private theorem survive {mid after : mem} {v w : val} {needle : Int} {ta tb}
    (fits : start+(n+1) ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i))
    (world : Realizes h ids m) (agree : Agrees h (LibcBuffer.contents ref xs start) ids m)
    (first : LibcClient.result ref (shorter xs) ids start needle m ta v mid)
    (second : LibcClient.result ref xs ids start needle mid tb w after) :
    LibcClient.result ref (shorter xs) ids start needle m E0 v after ∧
    LibcClient.result ref xs ids start needle m E0 w after := by
  have a := first.2.2.1
  have b := second.2.2.1
  have same := Mem.unchanged_on_trans _ _ _ _ a
    (Mem.unchanged_on_implies _ _ _ _ b fun _ _ valid _ =>
      Mem.valid_block_unchanged_on _ _ _ _ a valid)
  refine ⟨⟨rfl,first.2.1,same,first.2.2.2.1,?_⟩,⟨rfl,second.2.1,same,second.2.2.2⟩⟩
  intro hit
  have loc := located (shorter xs) needle
  rw [first.2.1]
  cases eq : memchr (shorter xs) needle with
  | none => exact (hit (first.2.2.2.1.mpr eq)).elim
  | some i =>
    rw [eq] at loc
    exact (LibcBuffer.load_eq_iff ref (shorter xs) (by omega) (fun j => range j.castSucc)
      (world.unchanged same) (restrict (agree.unchanged same)) i (convert_range .u8 needle)).mpr loc.1

variable {sc : Nat → ScopedDraft LibcMemchr.slots} {cc : Nat → ScopedDraft pairSlots}
    (s : LibcFunction.Ready sc) (c : LibcDifference.Ready cc)

def targetBound (n : Nat) :=
  sequenceCost standard pureCosts (callBound n)
    (sequenceCost standard pureCosts pureCosts (callBound (n+1)))

theorem budget_iff {s t xs} :
    standard.Holds (targetBound n) n s xs t ↔
      Budget s xs t (23 + 6*(n+(n+1))) 20 0 := by
  let ticks := fun k => 1 + ((6*k+7)+1)
  let total := 1 + (ticks n + (1 + (1 + (1 + (1 + ticks (n+1))))))
  change standard.Holds (costs ⟨fun _ => total⟩ ⟨fun _ => 20⟩ CResource.zero) n s xs t ↔ _
  rw [standard_iff,show 23 + 6*(n+(n+1)) = total by unfold total ticks; omega]
  exact Iff.rfl

theorem executes {needle : Int}
    (fits : start+(n+1) ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i))
    (arg : InRange .s32 needle)
    (world : Realizes h ids m) (agree : Agrees h (LibcBuffer.contents ref xs start) ids m)
    (visible : PTree.get (key searchSite) e = none)
    (held : LibcRegistry.saved le (LibcRegistry.vars compareLib)
      (LibcFunction.arguments (ids ref.id) start n needle))
    (xi : ExternalCalls) (caller : function) (k : cont) :
    let ge := globalenv (linked s c)
    Resource.Executes standard (targetBound n) n xi ge caller k e le m code
      (fun tr out after =>
        LibcPrice.count compareLib (observeLength le countSlot) n ∧
        LibcPrice.count compareLib (observeLength out countSlot) (n+1) ∧
        answer ge e ref (shorter xs) ids start needle m 5 tr out after ∧
        answer ge e ref xs ids start needle m 6 tr out after) := by
  intro ge
  have bound := extent_bound ref fits
  have small : InRange .u64 n := by
    change 0 ≤ (n : Int) ∧ (n : Int) < 18446744073709551616
    omega
  have big : InRange .u64 (n+1 : Nat) := by
    change 0 ≤ ((n+1 : Nat) : Int) ∧ ((n+1 : Nat) : Int) < 18446744073709551616
    omega
  have initial := ((search_count_iff small held n (n+1)).mpr ⟨rfl,Nat.le_refl _⟩).1
  have value := increment_value initial big
  have first := (search s c (xs := shorter xs) (by omega) (fun j => range j.castSucc)
    arg world (restrict agree) visible held xi caller (.Kseq (.Ssequence update (invokeCode 6)) k)
    (tempId 5)).2.2.2
  refine Resource.Executes.seq (standard_tick n) (atCount first) ?_
  rintro ta _ mid ⟨v,rfl,a⟩
  let pre := PTree.set (tempId 5) v le
  let next := PTree.set (tempId countSlot) (intValue .u64 (n+1 : Nat)) pre
  have eval := integer_exact value (preserved (v := v) (le := le) small held.2.2.1) ge e mid
  have step : Resource.Executes standard pureCosts n xi ge caller (.Kseq (invokeCode 6) k)
      e pre mid update (fun tr out after => tr = E0 ∧ out = next ∧ after = mid) :=
    Resource.Executes.set eval (standard_tick n _ _ rfl) ⟨rfl,rfl,rfl⟩
  refine Resource.Executes.seq (standard_tick n) step ?_
  rintro _ _ _ ⟨rfl,rfl,rfl⟩
  have fresh := updated (v := v) held
  have actual := ((search_count_iff big fresh (n+1) (n+1+1)).mpr ⟨rfl,Nat.le_refl _⟩).1
  have second := (search s c fits range arg (world.unchanged a.2.2.1)
    (agree.unchanged a.2.2.1) visible fresh xi caller k (tempId 6)).2.2.2
  refine Total.weaken (atCount (n := n) second) ?_
  rintro log last ⟨⟨_,after,done,w,rfl,b⟩,cost⟩
  have both := survive fits range world agree a b
  refine ⟨⟨_,after,done,initial,?_,?_⟩,cost⟩
  · have eq : observeLength (PTree.set (tempId 6) w next) countSlot = observeLength next countSlot := by
      funext i
      unfold observeLength
      erw [PTree.gso _ _ (show tempId countSlot ≠ tempId 6 by decide)]
    rw [eq]
    exact actual
  · rw [a.1,b.1]
    refine ⟨⟨v,temp_exact _ ?_,both.1⟩,⟨w,temp_exact _ (PTree.gss _ _ _),both.2⟩⟩
    erw [PTree.gso _ _ (show tempId 5 ≠ tempId 6 by decide),
      PTree.gso _ _ (show tempId 5 ≠ tempId countSlot by decide),PTree.gss]

/- A separate target consumer. ValidCast has no void-pointer to byte-pointer
conversion, so the source bound above ends at the second return. -/
def readAnswer (slot : Nat) :=
  Pointer.loadCode Copy.byte (.Ecast (.Etempvar (tempId slot) voidPtr) (ptrType Copy.byte))

variable {ge : genv} {tr out after} {needle : Int}

theorem read_hit {k slot : Nat} {bytes : Bytes k}
    (saved : answer ge e ref bytes ids start needle m slot tr out after)
    (hit : memchr bytes needle ≠ none) :
    ExactValue ge e out after (readAnswer slot) (intValue .u8 (convertInt .u8 needle)) := by
  obtain ⟨v,exactV,result⟩ := saved
  have load := result.2.2.2.2 (fun null => hit (result.2.2.2.1.mp null))
  rw [result.2.1] at exactV load
  obtain ⟨i,eq⟩ := Option.ne_none_iff_exists'.mp hit
  rw [eq] at exactV load
  exact Scan.load_byte (b := ids ref.id) (j := start + i.val) (cast_exact _ exactV rfl) load

/-- One hit in the shorter slice suffices to read and compare both
returned bytes. The consumer requires evidence of the shorter hit. -/
theorem consume (first : answer ge e ref (shorter xs) ids start needle m 5 tr out after)
    (second : answer ge e ref xs ids start needle m 6 tr out after)
    (hit : memchr (shorter xs) needle ≠ none) :
    ExactValue ge e out after (Scan.compareBytes .equalTo (readAnswer 5) (readAnswer 6))
      (intValue .s32 1) := by
  have more : memchr xs needle ≠ none := by
    intro miss
    have short := located (shorter xs) needle
    have long := located xs needle
    obtain ⟨i,eq⟩ := Option.ne_none_iff_exists'.mp hit
    rw [eq] at short
    rw [miss] at long
    exact long i.castSucc short.1
  have both := Scan.compareBytes_exact .equalTo rfl rfl (read_hit first hit) (read_hit second more)
    (convert_range .u8 needle) (convert_range .u8 needle)
  have eq : compareValues .equalTo (convertInt .u8 needle) (convertInt .u8 needle) = true :=
    decide_eq_true rfl
  rw [eq] at both
  exact both

/-- The empty prefix misses while the first byte of the extension
matches. Reusing the old count or overwriting the first result would
fail this observation. -/
example (first : answer ge e ref (shorter (n := 0) (fun _ => 7)) ids start 7 m 5 tr out after)
    (second : answer ge e ref (k := 1) (fun _ => 7) ids start 7 m 6 tr out after) :
    ExactValue ge e out after (.Etempvar (tempId 5) voidPtr) Vnullptr ∧
    ExactValue ge e out after (.Etempvar (tempId 6) voidPtr) (ptrValue Copy.byte (ids ref.id) start) := by
  obtain ⟨_,left,a⟩ := first
  obtain ⟨_,right,b⟩ := second
  rw [a.2.1] at left
  rw [b.2.1] at right
  simp [memchr,BoundedScan.scan,matchByte,show convertInt .u8 7 = 7 by decide,LibcBuffer.address] at left right
  exact ⟨left,right⟩

end Tests.LibcSequence
