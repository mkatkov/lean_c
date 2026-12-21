import LeanC.Printer.Execution
import Std.Data.String.ToInt

/-! Experimental ISO C11 output for one closed signed entry. The reader
accepts canonical UTF-8, with no includes, directives or macros. It reads
the entire file into typed CompCert C syntax. SimplExpr's transition
budget is a separate obligation. -/
namespace LeanC.Printer
open LeanC.Native LeanC.Native.Static
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (intOfZ)
open CompCert4Lean.Lib.Integers.Int (signed)

private def spelling (z : Int) :=
  if z = -2147483648 then "-2147483647 - 1" else z.repr

/-- Each node begins with an opening parenthesis supplied by its caller.
The minimum signed value never requires a token above INT_MAX. -/
private def inside : expr → Option (List Char)
  | .Econst_int w ty =>
    if ty = intType .s32 then some ((spelling (intOfZ (signed w))).toList ++ [')']) else none
  | .Ecast arg ty => do
    guard (ty = intType .s32)
    return ['i','n','t',')','('] ++ (← inside arg)
  | .Ebinop .Oadd a b ty => do
    guard (ty = intType .s32)
    return '(' :: ((← inside a) ++ [' ','+',' ','('] ++ (← inside b) ++ [')'])
  | _ => none

private def header := "int main(void) {\n  return (".toList
private def ending := ";\n}\n".toList
private def file (body : List Char) := (String.ofList (header ++ body ++ ending)).toUTF8

/-- The program shape proof below fixes the signature, locals, public
symbols and empty layouts. Select the only definition by prog_main. -/
private def print? (code : program) : Option ByteArray := do
  let [(name,.Gfun (.Internal fn))] := code.prog_defs | none
  guard (name = code.prog_main)
  let .Sreturn (some e) := fn.fn_body | none
  return file (← inside e)

/-- Consume through the closing delimiter. -/
private def number : List Char → Option (String × List Char)
  | [] => none
  | ')' :: cs => some ("",cs)
  | c :: cs => do
    let (s,rest) ← number cs
    return (String.ofList (c :: s.toList),rest)

private def literal? (cs : List Char) : Option (Csyntax.expr × List Char) := do
  let (s,rest) ← number cs
  if s = "-2147483647 - 1" then return (typedLiteral (-2147483648),rest)
  let n ← s.toInt?
  guard (-2147483648 < n ∧ n ≤ 2147483647 ∧ n.repr = s)
  return (typedLiteral n,rest)

/-- Parse immediately after an opening parenthesis. The input length is
a sufficient recursion bound. Every recursive call consumes a delimiter. -/
private def parse : Nat → List Char → Option (Csyntax.expr × List Char)
  | 0, _ => none
  | n+1, '(' :: cs => do
    let (a,' '::'+'::' '::'('::rest) ← parse n cs | none
    let (b,')'::tail) ← parse n rest | none
    return (.Ebinop .Oadd a b (intType .s32),tail)
  | n+1, 'i'::'n'::'t'::')'::'('::cs => do
    let (a,tail) ← parse n cs
    return (.Ecast a (intType .s32),tail)
  | _+1, cs => literal? cs

/-- This grammar has one entry declaration and no other bindings.
Reject invalid UTF-8, missing delimiters and any trailing text. -/
def readTyped (bytes : ByteArray) : Option Csyntax.program := do
  let chars := (← String.fromUTF8? bytes).toList
  guard (chars.take header.length = header)
  let (a,rest) ← parse chars.length (chars.drop header.length)
  guard (rest = ending)
  return typedEntry a

private theorem number_append (xs tail : List Char) (ok : ')' ∉ xs) :
    number (xs ++ ')' :: tail) = some (String.ofList xs,tail) := by
  induction xs with
  | nil => rfl
  | cons c xs ih =>
    rw [List.cons_append, number]
    · rw [ih (fun h => ok (.tail _ h))]
      simp
    · intro eq; subst c; exact ok (.head _)

private theorem decimal (z : Int) (c : Char) (hc : c ∈ z.repr.toList) :
    c.isDigit ∨ c = '-' := by
  rw [Int.repr_eq_ite] at hc
  split at hc
  · rw [Nat.toList_repr] at hc
    exact .inl (Nat.isDigit_of_mem_toDigits (by decide) (by decide) hc)
  · simp only [String.toList_append,String.reduceToList,List.cons_append,List.nil_append,
      List.mem_cons,Nat.toList_repr] at hc
    exact hc.elim Or.inr (fun h => .inl (Nat.isDigit_of_mem_toDigits (by decide) (by decide) h))

private theorem parse_literal {z : Int} (fits : Fits z) (tail : List Char) (n : Nat) :
    parse (n+1) ((spelling z).toList ++ ')' :: tail) = some (typedLiteral z,tail) := by
  by_cases special : z = -2147483648
  · subst z
    rfl
  have excluded : ∀ c ∈ z.repr.toList, c ≠ ')' ∧ c ≠ '(' ∧ c ≠ 'i' ∧ c ≠ ' ' := by
    intro c mem
    have d := decimal z c mem
    constructor
    · rintro rfl; revert d; decide
    constructor
    · rintro rfl; revert d; decide
    constructor
    · rintro rfl; revert d; decide
    · rintro rfl; revert d; decide
  have diff : z.repr ≠ "-2147483647 - 1" := by
    intro eq
    exact (excluded ' ' (by rw [eq]; decide)).2.2.2 rfl
  have ordinary : ∀ xs : List Char,
      (∀ c ∈ xs, c ≠ ')' ∧ c ≠ '(' ∧ c ≠ 'i' ∧ c ≠ ' ') →
      parse (n+1) (xs ++ ')' :: tail) = literal? (xs ++ ')' :: tail) := by
    rintro (_ | ⟨c,cs⟩) h
    · rfl
    have no := h c (.head _)
    rw [List.cons_append,parse]
    all_goals simp [no.2.1,no.2.2.1]
  rw [spelling,ite_eq_right special,ordinary _ excluded]
  have lt : -2147483648 < z := by unfold Fits at fits; omega
  simp [literal?,number_append _ tail (fun h => (excluded _ h).1 rfl),diff,lt,fits.2,guard]

/-- Reading any rendered subtree returns exactly the unconsumed suffix.
This prevents a valid prefix from hiding a different right operand. -/
private theorem roundTrip {e z} (h : Signed e z) :
    ∃ cs a, inside e = some cs ∧ Rendered e a z ∧
      ∀ fuel tail, cs.length ≤ fuel → parse fuel (cs ++ tail) = some (a,tail) := by
  induction h with
  | @literal z fits =>
    refine ⟨(spelling z).toList ++ [')'],_,?_,.literal fits,?_⟩
    · simp [integerLiteral,inside,observe_word fits]
    intro fuel tail bound
    cases fuel with
    | zero => simp at bound
    | succ n =>
      rw [List.append_assoc]
      exact parse_literal fits tail n
  | cast _ ih =>
    obtain ⟨cs,a,ok,rel,read⟩ := ih
    refine ⟨['i','n','t',')','('] ++ cs,_,?_,.cast rel,?_⟩
    · simp [inside,ok,guard]
    intro fuel tail bound
    simp at bound
    cases fuel with
    | zero => omega
    | succ n =>
      simp only [List.cons_append,List.nil_append,parse]
      rw [read n tail (by omega)]
      rfl
  | add _ _ fits left right =>
    obtain ⟨xs,a,l,ra,readA⟩ := left
    obtain ⟨ys,b,r,rb,readB⟩ := right
    refine ⟨'(' :: (xs ++ [' ','+',' ','('] ++ ys ++ [')']),_,?_,.add ra rb fits,?_⟩
    · simp [inside,l,r,guard]
    intro fuel tail bound
    simp at bound
    cases fuel with
    | zero => omega
    | succ n =>
      simp only [List.cons_append,List.nil_append,List.append_assoc,parse]
      rw [readA n _ (by omega)]
      simp
      rw [readB n _ (by omega)]
      rfl

private theorem read_file {cs : List Char} {a : Csyntax.expr}
    (read : ∀ fuel tail, cs.length ≤ fuel → parse fuel (cs ++ tail) = some (a,tail)) :
    readTyped (file cs) = some (typedEntry a) := by
  have utf (s : String) : String.fromUTF8? s.toUTF8 = some s := by
    cases s with
    | ofByteArray bytes h => simp [String.fromUTF8?,h]
  simp only [readTyped,file,utf]
  have enough : cs.length ≤ (header ++ (cs ++ ending)).length := by
    simp only [List.length_append]; omega
  simp only [List.length_append] at enough
  simp [guard,List.append_assoc,read _ ending enough]

/-- A file returning a single signed literal recovers that literal.
This describes the reader even on files supplied independently. -/
theorem read_literal {z : Int} (fits : Fits z) :
    readTyped ("int main(void) {\n  return (" ++
      (if z = -2147483648 then "-2147483647 - 1" else z.repr) ++ ");\n}\n").toUTF8 =
      some (typedEntry (typedLiteral z)) := by
  have read : readTyped (file ((spelling z).toList ++ [')'])) =
      some (typedEntry (typedLiteral z)) := by
    apply read_file
    intro fuel tail bound
    cases fuel with
    | zero => simp at bound
    | succ n => simpa using parse_literal fits tail n
  have chars : String.ofList (header ++ ((spelling z).toList ++ [')']) ++ ending) =
      "int main(void) {\n  return (" ++ spelling z ++ ");\n}\n" := by
    apply String.toList_injective
    simp [header,ending]
  unfold file at read
  rw [chars] at read
  exact read

private theorem total {code : program} (ok : Printable code) :
    ∃ bytes, print? code = some bytes ∧
      ∃ e z a, code = entry e ∧ Signed e z ∧ Rendered e a z ∧
        readTyped bytes = some (typedEntry a) := by
  obtain ⟨e,z,rfl,valid⟩ := ok
  obtain ⟨cs,a,emitted,rel,read⟩ := roundTrip valid
  refine ⟨file cs,?_,e,z,a,rfl,valid,rel,read_file read⟩
  simp [print?,entry,entryBody,Main.functionOf,Main.returning,guard,emitted]
  rfl

variable {p : CProgram.{u}} {src : CExpr DraftCtx CInt32Type}
    {body : CFunc.Body.{u} [] src} {h : p.ClosedExpressions body}

/-- Keep the delivered Clight program, its source and execution evidence
together with the domain proof. Only the Clight tree supplies output text. -/
structure File (h : p.ClosedExpressions body) where
  delivered : {code : program // h.Implements code}
  supported : Printable delivered.val

/-- Total emission on the supported domain. No fallback program. -/
def File.bytes (f : File h) : ByteArray :=
  (print? f.delivered.val).get (by
    obtain ⟨_,ok,_⟩ := total f.supported
    rw [ok]; rfl)

/-- The input is the exact admitted program. Its printed bytes parse in
their entirety into the corresponding typed return, including each cast. -/
theorem File.recovery (f : File h) :
    h.Implements f.delivered.val ∧
    ∃ e z a, f.delivered.val = entry e ∧ Signed e z ∧ Rendered e a z ∧
      readTyped f.bytes = some (typedEntry a) := by
  obtain ⟨bs,ok,rest⟩ := total f.supported
  have eq : f.bytes = bs := Option.some.inj ((Option.some_get _).trans ok)
  exact ⟨f.delivered.property,eq.symm ▸ rest⟩

/-- Check a property of the emitted source and the typed
expression read from it. The opening parenthesis belongs to the caller in
`inside`, so each rule below describes a complete operand. -/
theorem File.spelling_induction (f : File h)
    (P : List Char → Csyntax.expr → Int → Prop)
    (literal : ∀ z, Fits z →
      P ('(' :: (if z = -2147483648 then "-2147483647 - 1" else z.repr).toList ++ [')'])
        (typedLiteral z) z)
    (cast : ∀ cs a z, P cs a z →
      P ("(int)".toList ++ cs) (.Ecast a (intType .s32)) z)
    (add : ∀ xs ys a b x y, P xs a x → P ys b y → Fits (x+y) →
      P ('(' :: (xs ++ [' ','+',' '] ++ ys ++ [')'])) (.Ebinop .Oadd a b (intType .s32)) (x+y)) :
    ∃ cs a z,
      f.bytes = (String.ofList ("int main(void) {\n  return ".toList ++ cs ++ ";\n}\n".toList)).toUTF8 ∧
      readTyped f.bytes = some (typedEntry a) ∧ P cs a z ∧
      ∃ e, f.delivered.val = entry e ∧ Signed e z ∧ Rendered e a z := by
  have aux {e a z} (r : Rendered e a z) : ∃ cs, inside e = some cs ∧ P ('(' :: cs) a z := by
    induction r with
    | @literal z fits =>
      exact ⟨_,by simp [integerLiteral,inside,observe_word fits,spelling],literal z fits⟩
    | cast _ ih =>
      obtain ⟨cs,ok,prop⟩ := ih
      exact ⟨_,by simp [inside,ok,guard]; rfl,cast _ _ _ prop⟩
    | add _ _ fits l r =>
      obtain ⟨xs,ok,px⟩ := l
      obtain ⟨ys,yes,py⟩ := r
      exact ⟨'(' :: (xs ++ [' ','+',' ','('] ++ ys ++ [')']),
        by simp [inside,ok,yes,guard],by simpa using add _ _ _ _ _ _ px py fits⟩
  obtain ⟨_,e,z,a,eq,valid,rel,read⟩ := f.recovery
  obtain ⟨cs,ok,prop⟩ := aux rel
  have printed : print? f.delivered.val = some (file cs) := by
    rw [eq]
    simp [print?,entry,entryBody,Main.functionOf,Main.returning,guard,ok]
    rfl
  exact ⟨'(' :: cs,a,z,Option.some.inj ((Option.some_get _).trans printed),
    read,prop,_,eq,valid,rel⟩

/-- Parse a complete file and run the pinned typed C simplifier. -/
def readC (names : SimplExpr.FreshIdentContext) (bytes : ByteArray) : Option program := do
  let typed ← readTyped bytes
  match SimplExpr.transl_program names typed with
  | .OK code => some code
  | _ => none

/-- Compare the two programs against the same result and postcondition
for every cap. The additional two transitions are observable. -/
theorem File.execution (f : File h) :
    h.Implements f.delivered.val ∧ ∃ code,
      (∀ names, readC names f.bytes = some code) ∧
      (∃ s, initial_state code s) ∧
      ∀ i xi cap,
        (Runs f.delivered.val body.context (h.result i) xi cap ↔ 2 ≤ cap) ∧
        (Runs code body.context (h.result i) xi cap ↔ 4 ≤ cap) := by
  obtain ⟨source,e,z,u,eq,valid,rendered,parsed⟩ := f.recovery
  obtain ⟨b,tr,init,runs⟩ := rendered.program
  refine ⟨source,_,fun names => ?_,init,?_⟩
  · simp [readC,parsed,tr names]
  intro i xi cap
  have direct := valid.direct
  rw [← eq] at direct
  obtain ⟨s,start⟩ := direct.1
  obtain ⟨xs,last,path,done,_⟩ :=
    ((direct.2 body.context xi 2).mpr (Nat.le_refl _) s start).execution
  have same := ((source.returns_iff i xi _ _).mp ⟨s,_,last,start,path,done⟩).2
  have both := And.intro (direct.2 body.context xi cap) (runs body.context xi cap)
  unfold Runs CProgram.ClosedExpressions.Exit CProgram.ClosedExpressions.ExitAt at both ⊢
  rw [same] at both
  exact both

/-- Specialize to the original delivery's transition bound without
changing the source admission or compensating for the extra steps. -/
theorem File.preserves_exit_iff (f : File h) :
    ∃ code, (∀ names, readC names f.bytes = some code) ∧
      (∃ s, initial_state code s) ∧
      ∀ i xi, (∀ s, initial_state code s →
        Resource.Total xi (globalenv code) s (h.Outcome i s)) ↔ 4 ≤ body.tests + 2 := by
  obtain ⟨_,code,read,start,both⟩ := f.execution
  exact ⟨code,read,start,fun i xi => (both i xi _).2⟩

end LeanC.Printer
