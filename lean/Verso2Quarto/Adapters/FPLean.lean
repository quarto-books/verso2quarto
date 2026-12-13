import Verso2Quarto.Adapter

namespace Verso2Quarto.Adapters

open Lean (Json)

/-- Adapter for `leanprover/fp-lean` (and `Lean-zh/fp-lean-zh`) custom extensions. -/
def fpLeanAdapter : Adapter where
  name := "fp-lean"
  renderBlock? renderChildren _ container xs :=
    let n := container.name
    if n == `FPLean.Block.leanEvalSteps || n == `FPLeanZh.Block.leanEvalSteps then
      match extractHighlightedCode container.data with
      | some code =>
        let code := code.trimAsciiEnd.toString
        let fence := codeFence code
        some s!"{fence}lean\n{code}\n{fence}"
      | none => none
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
