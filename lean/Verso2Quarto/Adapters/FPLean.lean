import Verso2Quarto.Adapter

namespace Verso2Quarto.Adapters

open Lean (Json FromJson)
open SubVerso.Highlighting

/-- Adapter for `leanprover/fp-lean` (and `Lean-zh/fp-lean-zh`) custom extensions. -/
def fpLeanAdapter : Adapter where
  name := "fp-lean"
  renderBlock? renderChildren _ container xs :=
    let n := container.name
    if n == `FPLean.Block.leanEvalSteps || n == `FPLeanZh.Block.leanEvalSteps then
      match container.data with
      | .arr items =>
        let steps := items.toList.filterMap fun item =>
          match FromJson.fromJson? (α := Highlighted) item with
          | .ok hl => some (hl.deIndent hl.indentation).toString.trimAscii.toString
          | .error _ => none
        if steps.isEmpty then none
        else
          let code := String.intercalate "\n==>\n" steps
          let fence := codeFence code
          some s!"{fence}lean\n{code}\n{fence}"
      | _ => none
    else if n == `FPLean.Block.leanEqSteps || n == `FPLeanZh.Block.leanEqSteps then
      some (renderChildren xs)
    else if n == `FPLean.Block.leanEqReason || n == `FPLeanZh.Block.leanEqReason then
      let body := renderChildren xs
      if body.trimAscii.toString.isEmpty then some ""
      else some s!"::: \{.callout-note title=\"Reason\"}\n{body}\n:::"
    else if n == `FPLean.Block.creativeCommons || n == `FPLeanZh.Block.creativeCommons then
      some "::: {.callout-note title=\"License\"}\nLicensed under the Creative Commons Attribution 4.0 International License.\n:::"
    else if n == `FPLean.Block.shellCommand || n == `FPLeanZh.Block.shellCommand then
      let body := renderChildren xs
      match container.data with
      | .arr items =>
        match (items[0]? : Option Json) with
        | some (.str cmd) =>
          let cmdBlock := s!"```bash\n$ {cmd}\n```"
          some (if body.isEmpty then cmdBlock else s!"{cmdBlock}\n\n{body}")
        | _ => some body
      | _ => some body
    else if n == `FPLean.Block.shellCommands || n == `FPLeanZh.Block.shellCommands then
      match container.data with
      | .arr entries =>
        let lines := entries.toList.filterMap fun entry =>
          match entry with
          | .arr #[.str txt, .bool isCmd] =>
            let t := txt.trimAsciiEnd.toString
            some (if isCmd then s!"$ {t}" else t)
          | _ => none
        if lines.isEmpty then none
        else
          let body := String.intercalate "\n" lines
          let fence := codeFence body
          some s!"{fence}bash\n{body}\n{fence}"
      | _ => none
    else if n == `FPLean.Block.interaction || n == `FPLeanZh.Block.interaction then
      match container.data with
      | .arr entries =>
        let lines := entries.toList.filterMap fun entry =>
          match entry with
          | .arr #[.str txt, .str kind] =>
            let t := txt.trimAsciiEnd.toString
            some (if kind == "input" then s!"> {t}" else t)
          | _ => none
        if lines.isEmpty then none
        else
          let body := String.intercalate "\n" lines
          let fence := codeFence body
          some s!"{fence}text\n{body}\n{fence}"
      | _ => none
    else
      none
  renderInline? _ container _ :=
    let n := container.name
    if n == `FPLean.Inline.shellCommand || n == `FPLeanZh.Inline.shellCommand then
      match container.data.getStr? with
      | .ok cmd => some (inlineCode cmd)
      | .error _ => none
    else
      none

end Verso2Quarto.Adapters
