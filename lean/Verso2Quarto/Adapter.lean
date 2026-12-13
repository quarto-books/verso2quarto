import VersoManual

namespace Verso2Quarto

open Lean (Json Name FromJson)
open Verso.Doc
open Verso.Genre (Manual)
open Verso.Genre.Manual
open SubVerso.Highlighting

/-- Choose a backtick fence longer than any run of backticks in `code`. -/
def codeFence (code : String) : String := Id.run do
  let mut maxRun := 2
  let mut cur := 0
  for c in code.toList do
    if c == '`' then
      cur := cur + 1
      if cur > maxRun then maxRun := cur
    else
      cur := 0
  return String.ofList (List.replicate (maxRun + 1) '`')

/-- Choose an inline code delimiter longer than any backtick run in `code`. -/
def inlineCode (code : String) : String := Id.run do
  let mut maxRun := 0
  let mut cur := 0
  for c in code.toList do
    if c == '`' then
      cur := cur + 1
      if cur > maxRun then maxRun := cur
    else
      cur := 0
  let delim := String.ofList (List.replicate (maxRun + 1) '`')
  if code.startsWith "`" || code.endsWith "`" then
    s!"{delim} {code} {delim}"
  else
    s!"{delim}{code}{delim}"

/-- Extract plain Lean source code from a `Highlighted` JSON payload `(cfg, hls, defines)`, `Array Highlighted`, or `Highlighted`. -/
def extractHighlightedCode (data : Json) : Option String :=
  match data with
  | .arr #[_cfgJson, hlJson, _definesJson] =>
    match FromJson.fromJson? (α := Highlighted) hlJson with
    | .ok hl => some (hl.deIndent hl.indentation).toString
    | .error _ => none
  | .arr items =>
    let decoded := items.toList.filterMap fun item =>
      match FromJson.fromJson? (α := Highlighted) item with
      | .ok hl => some (hl.deIndent hl.indentation).toString
      | .error _ => none
    if decoded.isEmpty then none
    else some (String.intercalate "\n" decoded)
  | _ =>
    match FromJson.fromJson? (α := Highlighted) data with
    | .ok hl => some (hl.deIndent hl.indentation).toString
    | .error _ => none

/-- Extract `(Highlighted.Span.Kind, String)` from a `Block.leanOutput` / `Inline.leanOutput` JSON payload. -/
def extractLeanMessage (data : Json) : Option (Highlighted.Span.Kind × String) :=
  match FromJson.fromJson? (α := Highlighted.Message × Bool × List Name) data with
  | .ok (msg, _summarize, expandTraces) =>
    some (msg.severity, msg.toString expandTraces)
  | .error _ =>
    match FromJson.fromJson? (α := Highlighted.Message × Bool) data with
    | .ok (msg, _) => some (msg.severity, msg.toString)
    | .error _ =>
      match FromJson.fromJson? (α := Highlighted.Message) data with
      | .ok msg => some (msg.severity, msg.toString)
      | .error _ => none

/--
Pluggable adapter interface for rendering book-specific `Verso.Genre.Manual` extensions.
Callbacks `renderBlockChildren` and `renderInlineChildren` allow adapters to render nested
children without creating circular dependencies with `Render.lean`.
-/
structure Adapter where
  name : String
  renderBlock? :
    (renderChildren : Array (Block Manual) → String) →
    (useCallouts : Bool) →
    Manual.Block →
    Array (Block Manual) →
    Option String := fun _ _ _ _ => none
  renderInline? :
    (renderChildren : Array (Inline Manual) → String) →
    Manual.Inline →
    Array (Inline Manual) →
    Option String := fun _ _ _ => none

/--
Generic structural fallback adapter: inspects `container.data` by JSON shape
(`Highlighted`, `Highlighted.Goal`, `Highlighted.Message`) when no named adapter matches.
-/
def genericStructuralAdapter : Adapter where
  name := "generic-structural"
  renderBlock? _ _ container _ :=
    match extractHighlightedCode container.data with
    | some code =>
      let code := code.trimAsciiEnd.toString
      if code.isEmpty then none
      else
        let fence := codeFence code
        some s!"{fence}lean\n{code}\n{fence}"
    | none =>
      match FromJson.fromJson? (α := Array (Highlighted.Goal Highlighted)) container.data with
      | .ok goals =>
        if goals.isEmpty then none
        else
          let txt := String.intercalate "\n\n" (goals.toList.map (·.toString.trimAsciiEnd.toString))
          let fence := codeFence txt
          some s!"{fence}lean\n{txt}\n{fence}"
      | .error _ => none
  renderInline? _ container _ :=
    match extractHighlightedCode container.data with
    | some code =>
      let trimmed := code.trimAscii.toString
      if trimmed.isEmpty then none else some (inlineCode trimmed)
    | none =>
      match FromJson.fromJson? (α := Highlighted.Goal Highlighted) container.data with
      | .ok g => some (inlineCode g.toString.trimAscii.toString)
      | .error _ => none

end Verso2Quarto
