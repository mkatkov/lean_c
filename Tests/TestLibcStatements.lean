import LeanC.Native.BoundedScan

/-!
Experimental statement printing for delivered Clight bodies. The enclosing
printer is responsible for bindings and complete expression spellings.
This checks coverage and order in the printed text. It does not establish
recovery by a C parser or preservation of execution in C.
-/
namespace Tests.LibcStatements
open LeanC.Native
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident)

def indent (depth : Nat) := String.ofList (List.replicate (2 * depth) ' ')

/-- Use braced blocks for both arms, including an empty arm. A Clight
continue transfers control to the iteration statement. The corresponding
C continue would skip that statement, so reject it throughout the tree. -/
def render (expression : expr → Option String) (temp : ident → Option String)
    (s : statement) (depth : Nat) : Option String :=
  match s with
  | .Sskip => some ""
  | .Sset slot rhs => do
    return indent depth ++ (← temp slot) ++ " = " ++ (← expression rhs) ++ ";\n"
  | .Ssequence first second => do
    return (← render expression temp first depth) ++ (← render expression temp second depth)
  | .Sifthenelse guard yes no => do
    return indent depth ++ "if (" ++ (← expression guard) ++ ") {\n" ++
      (← render expression temp yes (depth+1)) ++ indent depth ++ "} else {\n" ++
      (← render expression temp no (depth+1)) ++ indent depth ++ "}\n"
  | .Sloop body iter => do
    return indent depth ++ "for (;;) {\n" ++ (← render expression temp body (depth+1)) ++
      (← render expression temp iter (depth+1)) ++ indent depth ++ "}\n"
  | .Sreturn none => some (indent depth ++ "return;\n")
  | .Sreturn (some result) => do
    return indent depth ++ "return " ++ (← expression result) ++ ";\n"
  | _ => none

/-- Define the supported Clight domain independently of the renderer.
The expression and temporary domains come from the enclosing delivery. -/
inductive Supported (E : expr → Prop) (T : ident → Prop) : statement → Prop where
  | skip : Supported E T .Sskip
  | set {i x} : T i → E x → Supported E T (.Sset i x)
  | seq {a b} : Supported E T a → Supported E T b → Supported E T (.Ssequence a b)
  | branch {x a b} : E x → Supported E T a → Supported E T b → Supported E T (.Sifthenelse x a b)
  | loop {a b} : Supported E T a → Supported E T b → Supported E T (.Sloop a b)
  | ret : Supported E T (.Sreturn none)
  | value {x} : E x → Supported E T (.Sreturn (some x))

variable {expression : expr → Option String} {temp : ident → Option String}

theorem total {E : expr → Prop} {T : ident → Prop} {s : statement}
    (printable : Supported E T s)
    (exprs : ∀ x, E x → ∃ text, expression x = some text)
    (temps : ∀ i, T i → ∃ name, temp i = some name) (depth : Nat) :
    ∃ text, render expression temp s depth = some text := by
  induction printable generalizing depth with
  | skip | ret => exact ⟨_,rfl⟩
  | set named ok =>
    obtain ⟨_,name⟩ := temps _ named
    obtain ⟨_,word⟩ := exprs _ ok
    simp [render,name,word]
  | seq _ _ l r =>
    obtain ⟨_,left⟩ := l depth
    obtain ⟨_,right⟩ := r depth
    simp [render,left,right]
  | branch ok _ _ l r =>
    obtain ⟨_,word⟩ := exprs _ ok
    obtain ⟨_,left⟩ := l (depth+1)
    obtain ⟨_,right⟩ := r (depth+1)
    simp [render,word,left,right]
  | loop _ _ l r =>
    obtain ⟨_,left⟩ := l (depth+1)
    obtain ⟨_,right⟩ := r (depth+1)
    simp [render,left,right]
  | value ok =>
    obtain ⟨_,word⟩ := exprs _ ok
    simp [render,word]

/-- The loop initializes once, tests the extent before the probe and
places the increment after the complete branching statement. -/
theorem scan_spelling {slot : ident} {extent probe hit miss : expr}
    {name zero bound test yes no step : String}
    (named : temp slot = some name)
    (initial : expression (integerLiteral .u64 0) = some zero)
    (guard : expression (Scan.guard slot extent) = some bound)
    (check : expression probe = some test)
    (found : expression hit = some yes)
    (absent : expression miss = some no)
    (increment : expression (.Ebinop .Oadd (Heap.Copy.counter slot)
      (integerLiteral .u64 1) (intType .u64)) = some step)
    (d : Nat) :
    render expression temp
      (Scan.init slot extent probe (.Sreturn (some hit)) (.Sreturn (some miss))) d =
    some (indent d ++ name ++ " = " ++ zero ++ ";\n" ++
      indent d ++ "for (;;) {\n" ++
      indent (d+1) ++ "if (" ++ bound ++ ") {\n" ++
      indent (d+2) ++ "if (" ++ test ++ ") {\n" ++
      indent (d+3) ++ "return " ++ yes ++ ";\n" ++
      indent (d+2) ++ "} else {\n" ++
      indent (d+2) ++ "}\n" ++
      indent (d+1) ++ "} else {\n" ++
      indent (d+2) ++ "return " ++ no ++ ";\n" ++
      indent (d+1) ++ "}\n" ++
      indent (d+1) ++ name ++ " = " ++ step ++ ";\n" ++
      indent d ++ "}\n") := by
  simp [Scan.init,Scan.loop,Scan.body,Scan.advance,render,named,initial,guard,check,found,absent,
    increment,String.append_assoc]

example (expression : expr → Option String) (temp : ident → Option String) (d : Nat) :
    render expression temp (.Sloop (.Ssequence .Sskip .Scontinue) .Sskip) d = none := by
  simp [render]

end Tests.LibcStatements
