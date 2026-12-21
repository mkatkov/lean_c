import Tests.TestPrinterPreservation

/-!
A certificate for the arithmetic and character set of the emitted C11
fragment. This is a relation on the printer's characters and the existing
reader's typed tree. The evidence is a proposition.
A corresponding hosted front end must decode these basic source bytes as
ASCII with LF newlines, leave the identifiers free of macro substitution,
support the file's size and nesting, bind main and implement these local
typing and evaluation rules. Process exit status and target timings are
separate from the signed result returned by main.
-/
namespace TestPrinterC11
open LeanC LeanC.Native LeanC.Printer
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Flocq.IEEE754.Binary
open TestPrinterPreservation
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Unsuffixed, nonnegative token. Zero is the single octal digit 0.
No nonzero value starts with an octal prefix. -/
def Numeral (digits : List Char) (n : Nat) : Prop :=
  digits ≠ [] ∧ (∀ d ∈ digits, d.isDigit) ∧
  (if n = 0 then digits = ['0'] else digits.head? ≠ some '0') ∧
  (String.ofList digits).toNat? = some n

private theorem nonzero_head (n : Nat) (pos : 0 < n) :
    (Nat.toDigits 10 n).head? ≠ some '0' := by
  induction n using Nat.strongRecOn with
  | ind n ih =>
    by_cases single : n < 10
    · simp [Nat.toDigits_of_lt_base single, Nat.ne_of_gt pos]
    have positive : 0 < n / 10 := by omega
    have nozero := ih (n/10) (by omega) positive
    rw [Nat.toDigits_of_base_le (by decide) (by omega : 10 ≤ n)]
    generalize eq : Nat.toDigits 10 (n/10) = ds at *
    cases ds with
    | nil => exact (Nat.toDigits_ne_nil eq).elim
    | cons => exact nozero

theorem numeral (n : Nat) : Numeral n.repr.toList n := by
  refine ⟨by rw [Nat.toList_repr]; exact Nat.toDigits_ne_nil,?_,?_,
    by rw [String.ofList_toList,Nat.toNat?_repr]⟩
  · rw [Nat.toList_repr]
    exact fun _ h => Nat.isDigit_of_mem_toDigits (by decide) (by decide) h
  · rw [Nat.toList_repr]
    split
    · subst n
      rfl
    · exact nonzero_head _ (by omega)

def InInt (lo hi z : Int) := lo ≤ z ∧ z ≤ hi

/-- The typed tree uses pinned int32 words. The mathematical integer
result and the range check at each operation are independent of those
words. A cast consumes one operand and every binary sum or difference
is fully parenthesized, so the outer operators cannot capture it. -/
inductive Checked (lo hi : Int) : List Char → Csyntax.expr → Int → Prop
  | token {ds n} (ok : Numeral ds n) (small : n ≤ 2147483647) (fits : InInt lo hi n) :
      Checked lo hi ds (.Eval (.Vint (word n)) (intType .s32)) n
  | neg {ds n} (ok : Numeral ds n) (small : n ≤ 2147483647) (pos : InInt lo hi n)
      (fits : InInt lo hi (-n : Int)) :
      Checked lo hi ('-' :: ds) (.Eunop .Oneg (.Eval (.Vint (word n)) (intType .s32))
        (intType .s32)) (-n : Int)
  | group {xs a x} (child : Checked lo hi xs a x) :
      Checked lo hi ('(' :: xs ++ [')']) a x
  | cast {xs a x} (child : Checked lo hi xs a x) :
      Checked lo hi ("(int)".toList ++ xs) (.Ecast a (intType .s32)) x
  | sub {xs ys a b x y} (l : Checked lo hi xs a x) (r : Checked lo hi ys b y)
      (fits : InInt lo hi (x-y)) :
      Checked lo hi ('(' :: (xs ++ [' ','-',' '] ++ ys ++ [')']))
        (.Ebinop .Osub a b (intType .s32)) (x-y)
  | add {xs ys a b x y} (l : Checked lo hi xs a x) (r : Checked lo hi ys b y)
      (fits : InInt lo hi (x+y)) :
      Checked lo hi ('(' :: (xs ++ [' ','+',' '] ++ ys ++ [')']))
        (.Ebinop .Oadd a b (intType .s32)) (x+y)

variable {lo hi : Int}

theorem Checked.range {xs a x} (h : Checked lo hi xs a x) : InInt lo hi x := by
  induction h <;> assumption

private theorem literal (range : ∀ x, Fits x → InInt lo hi x) (z : Int) (fits : Fits z) :
    Checked lo hi ('(' :: (if z = -2147483648 then "-2147483647 - 1" else z.repr).toList ++ [')'])
      (typedLiteral z) z := by
  by_cases special : z = -2147483648
  · subst z
    exact .sub (.neg (numeral 2147483647) (by decide) (range _ (by decide)) (range _ (by decide)))
      (.token (numeral 1) (by decide) (range _ (by decide))) (range _ (by decide))
  rw [ite_eq_right special,typedLiteral,ite_eq_right special,Int.repr_eq_ite]
  by_cases negative : z < 0
  · rw [ite_eq_left negative,ite_eq_right (by omega : ¬ 0 ≤ z)]
    have small : (-z).toNat ≤ 2147483647 := by unfold Fits at fits; omega
    have inner : InInt lo hi (-z).toNat := range _ (by unfold Fits; omega)
    have outer : InInt lo hi (-((-z).toNat : Int)) := range _ (by unfold Fits; omega)
    have ok := Checked.group (.neg (numeral (-z).toNat) small inner outer)
    rw [Int.toNat_of_nonneg (by omega : 0 ≤ -z),Int.neg_neg] at ok
    exact ok
  · rw [ite_eq_right negative,ite_eq_left (by omega : 0 ≤ z)]
    have small : z.toNat ≤ 2147483647 := by unfold Fits at fits; omega
    have ok := Checked.group (.token (numeral z.toNat) small (range _ (by unfold Fits; omega)))
    rw [Int.toNat_of_nonneg (by omega : 0 ≤ z)] at ok
    exact ok

/-- Exact requirement for all signed I32 literals at the default int
type. Narrower targets can still accept individual expressions. -/
theorem literals_iff :
    (∀ z, Fits z →
      Checked lo hi ('(' :: (if z = -2147483648 then "-2147483647 - 1" else z.repr).toList ++ [')'])
        (typedLiteral z) z) ↔ lo ≤ -2147483648 ∧ 2147483647 ≤ hi := by
  constructor
  · intro h
    exact ⟨(h _ (by decide : Fits (-2147483648))).range.1,
      (h _ (by decide : Fits 2147483647)).range.2⟩
  · intro h
    exact literal (by unfold Fits InInt; omega)

/-- An int implementation with a symmetric signed range cannot admit
the complete family, even though every positive token fits. -/
theorem symmetric_rejected : ¬ Checked (-2147483647) 2147483647 "(-2147483647 - 1)".toList
    (typedLiteral (-2147483648)) (-2147483648) := fun check =>
  (by decide : ¬ (-2147483647 : Int) ≤ -2147483648) check.range.1

private abbrev alphabet := "int main(void) {\nreturn+-;}".toList

/-- The complete source needs only these basic characters. In particular
there is no introducer for trigraphs, splices, comments, directives,
string or character literals. -/
abbrev Basic (cs : List Char) := ∀ c ∈ cs,
    c.isDigit = true ∨ c ∈ alphabet

private theorem append {xs ys} (a : Basic xs) (b : Basic ys) : Basic (xs ++ ys) :=
  fun c mem => (List.mem_append.mp mem).elim (a c) (b c)

private theorem digits {ds n} (ok : Numeral ds n) : Basic ds :=
  fun _ h => .inl (ok.2.1 _ h)

theorem Checked.basic {xs a x} (h : Checked lo hi xs a x) : Basic xs := by
  induction h with
  | token ok => exact digits ok
  | neg ok => exact append (xs := ['-']) (by decide) (digits ok)
  | group _ ih => exact append (xs := ['(']) (by decide) (append ih (by decide))
  | cast _ ih => exact append (by decide) ih
  | sub _ _ _ l r | add _ _ _ l r =>
    exact append (xs := ['(']) (by decide) (append (append (append l (by decide)) r) (by decide))

/-- One source byte per character, including the terminating LF.
No trigraph, escape, comment or preprocessing directive can begin here. -/
theorem Basic.bytes {cs} (ok : Basic cs) :
    (String.ofList cs).toUTF8.data.toList = cs.map (fun c => c.val.toUInt8) ∧
    ∀ c ∈ cs, c ∉ "?#%/\\\"'\x00".toList := by
  have single : ∀ c ∈ cs, c.utf8Size = 1 := by
    intro c mem
    rcases ok c mem with digit | fixed
    · have h := (Char.isDigit_iff_toNat.mp digit).2
      change c.val.toNat ≤ 57 at h
      rw [Char.utf8Size_eq_one_iff,UInt32.le_iff_toNat_le]
      exact Nat.le_trans h (by decide)
    · exact (by decide : ∀ x ∈ alphabet, x.utf8Size = 1) c fixed
  constructor
  · change cs.flatMap String.utf8EncodeChar = _
    induction cs with
    | nil => rfl
    | cons c cs ih =>
      rw [List.flatMap_cons,String.utf8EncodeChar_eq_singleton (single _ (.head _)),
        ih (fun x h => ok _ (.tail _ h)) (fun x h => single _ (.tail _ h))]
      rfl
  · intro c mem bad
    exact (by decide : ∀ x ∈ "?#%/\\\"'\x00".toList,
      ¬(x.isDigit = true ∨ x ∈ alphabet)) c bad (ok _ mem)

variable {p : CProgram.{u}} {src : CExpr DraftCtx CInt32Type}
    {body : CFunc.Body.{u} [] src} {h : p.ClosedExpressions body}

open CompCert4Lean.Foundation.Numbers.Rocq.Coq (intOfZ)
open CompCert4Lean.Lib.Integers.Int (signed)

/-- The mathematical signed result, before any host-specific conversion
of main's return to an environment status. -/
private theorem result (f : Printer.File h) {e z}
    (eq : f.delivered.val = entry e) (valid : Signed e z) (fits : Fits z)
    (i : body.inputs) : z = h.result i := by
  have direct := valid.direct
  rw [← eq] at direct
  obtain ⟨s,init⟩ := direct.1
  obtain ⟨xs,last,path,done,_⟩ :=
    ((direct.2 body.context Main.noProviders 2).mpr (Nat.le_refl _) s init).execution
  have same : word z = word (h.result i) :=
    ((f.delivered.property.returns_iff i Main.noProviders _ _).mp ⟨s,_,last,init,path,done⟩).2
  have range := (f.delivered.property.runs i Main.noProviders s init).1
  change -2147483648 ≤ h.result i ∧ h.result i < 2147483648 at range
  have bound : Fits (h.result i) := by unfold Fits; omega
  exact (observe_word fits).symm.trans
    ((congrArg (fun w => intOfZ (signed w)) same).trans (observe_word bound))

/-- The same bytes and typed return work at every enclosing int range.
The projected Clight execution proof still uses its pinned target. -/
theorem boundary (f : Printer.File h) (names : SimplExpr.FreshIdentContext) :
    Preserved f (recover f names).val ∧
    ∃ cs a z,
      f.bytes = (String.ofList ("int main(void) {\n  return ".toList ++ cs ++ ";\n}\n".toList)).toUTF8 ∧
      Basic ("int main(void) {\n  return ".toList ++ cs ++ ";\n}\n".toList) ∧
      readTyped f.bytes = some (typedEntry a) ∧ (∀ i, z = h.result i) ∧
      ∀ low high : Int, low ≤ -2147483648 → 2147483647 ≤ high → Checked low high cs a z := by
  let P := fun cs a z => ∀ low high : Int,
    low ≤ -2147483648 → 2147483647 ≤ high → Checked low high cs a z
  obtain ⟨cs,a,z,bytes,parsed,checks,e,eq,valid,_⟩ := f.spelling_induction P
    (fun z fit _ _ l u => literals_iff.mpr ⟨l,u⟩ z fit)
    (fun _ _ _ child l u ll uu => .cast (child l u ll uu))
    (fun _ _ _ _ _ _ left right fits l u ll uu =>
      .add (left l u ll uu) (right l u ll uu) (by unfold InInt; unfold Fits at fits; omega))
  have core := checks (-2147483648) 2147483647 (by decide) (by decide)
  exact ⟨(recover f names).property,cs,a,z,bytes,append (append (by decide) core.basic)
    (by decide),parsed,result f eq valid core.range,checks⟩

end TestPrinterC11
