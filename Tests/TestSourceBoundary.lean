import Lean.Elab.Command
import LeanC.Contract.Sequence

/-! Contract composition and substitution must be usable without even
the local Clight models or any backend modules. -/
open Lean in
run_cmd do
  let excluded := [`LeanC.Clight, `LeanC.Native, `LeanC.Printer, `CompCert4Lean]
  for mod in (← getEnv).header.moduleNames do
    if excluded.any (·.isPrefixOf mod) then
      throwError "Source sequencing imports {mod}"
