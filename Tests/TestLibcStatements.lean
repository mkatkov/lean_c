import LeanC.Native.BoundedScan
import LeanC.Printer.Library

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

export LeanC.Printer.Library (indent)
open LeanC.Printer.Library (statements)

/-- The scan dialect flattens sequences and has no linked calls. -/
abbrev render := statements false (fun _ => none)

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
  unfold render
  induction printable generalizing depth with
  | skip | ret => exact ⟨_,rfl⟩
  | set named ok =>
    obtain ⟨_,name⟩ := temps _ named
    obtain ⟨_,word⟩ := exprs _ ok
    simp [statements,name,word]
  | seq _ _ l r =>
    obtain ⟨_,left⟩ := l depth
    obtain ⟨_,right⟩ := r depth
    simp [statements,left,right]
  | branch ok _ _ l r =>
    obtain ⟨_,word⟩ := exprs _ ok
    obtain ⟨_,left⟩ := l (depth+1)
    obtain ⟨_,right⟩ := r (depth+1)
    simp [statements,word,left,right]
  | loop _ _ l r =>
    obtain ⟨_,left⟩ := l (depth+1)
    obtain ⟨_,right⟩ := r (depth+1)
    simp [statements,left,right]
  | value ok =>
    obtain ⟨_,word⟩ := exprs _ ok
    simp [statements,word]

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
  simp [Scan.init,Scan.loop,Scan.body,Scan.advance,render,statements,named,initial,guard,check,found,absent,
    increment,String.append_assoc]

example (expression : expr → Option String) (temp : ident → Option String) (d : Nat) :
    render expression temp (.Sloop (.Ssequence .Sskip .Scontinue) .Sskip) d = none := by
  simp [render,statements]

end Tests.LibcStatements
