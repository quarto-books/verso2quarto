import Verso2Quarto.Adapter

namespace Verso2Quarto.Adapters

open Lean (Json FromJson)
open SubVerso.Highlighting

private structure TPiLCodeItem where
  code : Highlighted
  output : Option Highlighted.Message := none
  trailing : String := ""
  deriving FromJson

private def formatLeanOutputComment (msg : Highlighted.Message) : String :=
  let txt := msg.toString.trimAscii.toString
  let sevPrefix := match msg.severity with
    | .error => "error: "
    | .warning => "warning: "
    | .info => ""
  if txt.contains '\n' then
    s!"/-\n{sevPrefix}{txt}\n-/"
  else
    s!"-- {sevPrefix}{txt}"

private def renderTPiLLeanBlock (data : Json) : Option String := do
  let .arr items := data | none
  let showCode ← (items[0]? : Option Json) >>= fun j => j.getBool?.toOption
  if !showCode then
    return ""
  let .arr codeItems := (items[2]? : Option Json).getD (.arr #[]) | none
  let mut buf := ""
  for itemJson in codeItems do
    let .ok (item : TPiLCodeItem) := FromJson.fromJson? itemJson | continue
    buf := buf ++ item.code.toString
    if let some msg := item.output then
      let cmt := formatLeanOutputComment msg
      if buf.endsWith "\n" then
        buf := buf ++ cmt ++ "\n"
      else
        buf := buf ++ "\n" ++ cmt ++ "\n"
    buf := buf ++ item.trailing
  let finalCode := buf.trimAsciiEnd.toString
  if finalCode.isEmpty then
    return ""
  let fence := codeFence finalCode
  return s!"{fence}lean\n{finalCode}\n{fence}"

/-- Adapter for `leanprover/theorem_proving_in_lean4` (and `Lean-zh/tp-lean-zh`) custom extensions. -/
def tpilAdapter : Adapter where
  name := "tpil"
  renderBlock? _ _ container _ :=
    let n := container.name
    if n == `TPiL.Block.lean || n == `TPiLZh.Block.lean then
      renderTPiLLeanBlock container.data
    else if n == `TPiL.Block.leanAnchor || n == `TPiLZh.Block.leanAnchor then
      match extractHighlightedCode container.data with
      | some code =>
        let code := code.trimAsciiEnd.toString
        let fence := codeFence code
        some s!"{fence}lean\n{code}\n{fence}"
      | none => none
    else if n == `TPiL.Block.goals || n == `TPiLZh.Block.goals then
      match FromJson.fromJson? (α := Array (Highlighted.Goal Highlighted)) container.data with
      | .ok goals =>
        let txt := String.intercalate "\n\n" (goals.toList.map (·.toString.trimAsciiEnd.toString))
        let fence := codeFence txt
        some s!"{fence}lean\n{txt}\n{fence}"
      | .error _ => none
    else
      none
  renderInline? _ container _ :=
    let n := container.name
    if n == `TPiL.Inline.kbd || n == `TPiLZh.Inline.kbd then
      match container.data with
      | .arr items =>
        match (items[0]? : Option Json) with
        | some (.str k) => some (inlineCode k)
        | _ => none
      | .str k => some (inlineCode k)
      | _ => none
    else if n == `TPiL.Inline.goal || n == `TPiLZh.Inline.goal then
      match FromJson.fromJson? (α := Highlighted.Goal Highlighted) container.data with
      | .ok g => some (inlineCode g.toString.trimAscii.toString)
      | .error _ => none
    else
      none

end Verso2Quarto.Adapters
