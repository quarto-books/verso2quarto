import VersoManual
import Verso2Quarto.Config

namespace Verso2Quarto

open Lean (Json Name FromJson)
open Verso.Doc
open Verso.Genre (Manual)
open Verso.Genre.Manual
open SubVerso.Highlighting

/-- Context passed down during Quarto Markdown rendering. -/
structure RenderContext where
  config : ExportConfig
  externalTags : Std.HashMap InternalId Verso.Multi.Link := {}
  /-- Path of the current `.qmd` file relative to book root (e.g., `#[]` for `index.qmd`, `#["intro"]` for `intro.qmd`). -/
  currentFile : Array String := #[]
  /-- Mapping from Verso's internal `Link.path` (sluggified) to clean Quarto `.qmd` path components. -/
  pathMap : Std.HashMap (Array String) (Array String) := {}
  /-- Current markdown heading level (1 = `#`, 2 = `##`, etc.). -/
  headerLevel : Nat := 1

private def repeatChar (c : Char) (n : Nat) : String :=
  String.ofList (List.replicate n c)

private def indentLines (prefixStr : String) (text : String) : String :=
  let lines := text.splitOn "\n"
  String.intercalate "\n" (lines.map fun l => if l.isEmpty then prefixStr.trimAsciiEnd.toString else prefixStr ++ l)

/-- Choose a backtick fence longer than any run of backticks in `code`. -/
private def codeFence (code : String) : String := Id.run do
  let mut maxRun := 2
  let mut cur := 0
  for c in code.toList do
    if c == '`' then
      cur := cur + 1
      if cur > maxRun then maxRun := cur
    else
      cur := 0
  return repeatChar '`' (maxRun + 1)

/-- Choose an inline code delimiter longer than any backtick run in `code`. -/
private def inlineCode (code : String) : String := Id.run do
  let mut maxRun := 0
  let mut cur := 0
  for c in code.toList do
    if c == '`' then
      cur := cur + 1
      if cur > maxRun then maxRun := cur
    else
      cur := 0
  let delim := repeatChar '`' (maxRun + 1)
  if code.startsWith "`" || code.endsWith "`" then
    s!"{delim} {code} {delim}"
  else
    s!"{delim}{code}{delim}"

/-- Escape YAML string values. -/
def yamlQuote (s : String) : String :=
  let escaped := s.replace "\\" "\\\\" |>.replace "\"" "\\\"" |>.replace "\n" " "
  s!"\"{escaped}\""

/-- Convert a `Link.path` (`Array String`) to a `.qmd` file path relative to book root. -/
def qmdPathFromRoot (path : Array String) : Array String :=
  if path.isEmpty then
    #["index.qmd"]
  else
    let last := path[path.size - 1]!
    path.pop.push (last ++ ".qmd")

/-- Compute a relative link from `fromFile` (`.qmd` components) to `toPath` (Verso `Path`) + optional `#id`. -/
def relativeQmdLink (fromFile : Array String) (toPath : Array String) (htmlId : String) : String :=
  let fromDir := if fromFile.isEmpty then #[] else fromFile.pop
  let targetFile := qmdPathFromRoot toPath
  -- Find common prefix length
  let common := Id.run do
    let mut i := 0
    while i < fromDir.size && i + 1 < targetFile.size && fromDir[i]! == targetFile[i]! do
      i := i + 1
    return i
  let ups := List.replicate (fromDir.size - common) ".."
  let rest := (targetFile.extract common targetFile.size).toList
  let relPath := String.intercalate "/" (ups ++ rest)
  if htmlId.isEmpty then relPath else s!"{relPath}#{htmlId}"

/-- Extract plain Lean source code from a `Highlighted` JSON payload `(cfg, hls, defines)` or `hls`. -/
private def extractHighlightedCode (data : Json) : Option String :=
  match data with
  | .arr #[_cfgJson, hlJson, _definesJson] =>
    match FromJson.fromJson? (α := Highlighted) hlJson with
    | .ok hl =>
      let i := hl.indentation
      some (hl.deIndent i).toString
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
    | .ok hl =>
      let i := hl.indentation
      some (hl.deIndent i).toString
    | .error _ => none

private structure RefInfo where
  canonicalName : String
  domain : Option Name := none
  remote : Option String := none
  resolvedDestination : Option Verso.Multi.Link := none
  deriving FromJson

/-- Extract `(Highlighted.Span.Kind, String)` from a `Block.leanOutput` / `Inline.leanOutput` JSON payload. -/
private def extractLeanMessage (data : Json) : Option (Highlighted.Span.Kind × String) :=
  match FromJson.fromJson? (α := Highlighted.Message × Bool × List Name) data with
  | .ok (msg, _summarize, expandTraces) =>
    some (msg.severity, msg.toString expandTraces)
  | .error _ =>
    match FromJson.fromJson? (α := Highlighted.Message × Bool) data with
    | .ok (msg, _) => some (msg.severity, msg.toString)
    | .error _ => none

private def calloutKind : Highlighted.Span.Kind → String
  | .error => "callout-caution"
  | .warning => "callout-warning"
  | .info => "callout-note"

private def calloutTitle : Highlighted.Span.Kind → String
  | .error => "Lean Error"
  | .warning => "Lean Warning"
  | .info => "Output"

/-- Render an `Inline Manual` to Quarto Markdown. -/
partial def renderInline (ctxt : RenderContext) : Inline Manual → String
  | .text s => s
  | .emph xs => s!"*{String.join (xs.toList.map (renderInline ctxt))}*"
  | .bold xs => s!"**{String.join (xs.toList.map (renderInline ctxt))}**"
  | .code s => inlineCode s
  | .math .inline s => s!"${s}$"
  | .math .display s => s!"\n$$\n{s}\n$$\n"
  | .linebreak _ => " "
  | .link xs url =>
    let label := String.join (xs.toList.map (renderInline ctxt))
    s!"[{label}]({url})"
  | .footnote _ xs =>
    let body := String.join (xs.toList.map (renderInline ctxt))
    s!"^[{body}]"
  | .image alt url =>
    s!"![{alt}]({url})"
  | .concat xs =>
    String.join (xs.toList.map (renderInline ctxt))
  | .other container xs =>
    renderCustomInline ctxt container xs

where
  renderCustomInline (ctxt : RenderContext) (container : Manual.Inline) (xs : Array (Inline Manual)) : String :=
    let fallback := String.join (xs.toList.map (renderInline ctxt))
    let n := container.name
    if n == `Verso.Genre.Manual.Inline.ref then
      match FromJson.fromJson? (α := RefInfo) container.data with
      | .ok info =>
        match info.resolvedDestination with
        | some dest =>
          let href :=
            if info.remote.isSome then
              dest.link
            else
              let targetPath := ctxt.pathMap[dest.path]?.getD dest.path
              relativeQmdLink (qmdPathFromRoot ctxt.currentFile) targetPath dest.htmlId.toString
          s!"[{fallback}]({href})"
        | none => fallback
      | .error _ => fallback
    else if n == `Verso.Genre.Manual.Inline.lean
         || n == `Verso.Genre.Manual.ExternalLean.Inline.lean
         || n == `Verso.Genre.Manual.InlineLean.Inline.lean
         || n == `Verso.Genre.Manual.InlineLean.Inline.name
         || n == `Verso.Genre.Manual.Docstring.Inline.conv
         || n == `Verso.Genre.Manual.tacticInline then
      match extractHighlightedCode container.data with
      | some code => inlineCode code.trimAscii.toString
      | none => fallback
    else if n == `Verso.Genre.Manual.Inline.leanOutput
         || n == `Verso.Genre.Manual.ExternalLean.Inline.leanOutput
         || n == `Verso.Genre.Manual.InlineLean.Inline.leanOutput then
      match extractLeanMessage container.data with
      | some (_, msg) => inlineCode msg.trimAscii.toString
      | none => fallback
    else if n == `Verso.Genre.Manual.deftech
         || n == `Verso.Genre.Manual.tech
         || n == `Verso.Genre.Manual.Inline.deftech
         || n == `Verso.Genre.Manual.Inline.tech then
      s!"*{fallback}*"
    else if n == `FPLean.Inline.shellCommand then
      match container.data.getStr? with
      | .ok cmd => inlineCode cmd
      | .error _ => inlineCode fallback
    else if n == `Verso.Genre.Manual.Inline.option
         || n == `Verso.Genre.Manual.Inline.tactic then
      inlineCode fallback
    else if n == `Verso.Genre.Manual.Inline.margin then
      s!"[{fallback}]\{.aside}"
    else if n == `Verso.Genre.Manual.Inline.draft then
      fallback
    else
      fallback

/-- Render a `Block Manual` to Quarto Markdown. -/
partial def renderBlock (ctxt : RenderContext) : Block Manual → String
  | .para xs =>
    String.join (xs.toList.map (renderInline ctxt))
  | .code s =>
    let fence := codeFence s
    s!"{fence}\n{s}\n{fence}"
  | .ul items =>
    let rendered := items.toList.map fun item =>
      let body := String.intercalate "\n\n" (item.contents.toList.map (renderBlock ctxt))
      let lines := body.splitOn "\n"
      match lines with
      | [] => "-"
      | first :: rest =>
        let firstLine := s!"- {first}"
        let restLines := rest.map fun l => if l.isEmpty then "" else "  " ++ l
        String.intercalate "\n" (firstLine :: restLines)
    String.intercalate "\n" rendered
  | .ol start items =>
    let rendered := items.toList.zipIdx.map fun (item, idx) =>
      let num := start + Int.ofNat idx
      let prefixStr := s!"{num}. "
      let pad := repeatChar ' ' prefixStr.length
      let body := String.intercalate "\n\n" (item.contents.toList.map (renderBlock ctxt))
      let lines := body.splitOn "\n"
      match lines with
      | [] => prefixStr
      | first :: rest =>
        let firstLine := prefixStr ++ first
        let restLines := rest.map fun l => if l.isEmpty then "" else pad ++ l
        String.intercalate "\n" (firstLine :: restLines)
    String.intercalate "\n" rendered
  | .dl items =>
    let rendered := items.toList.map fun item =>
      let term := String.join (item.term.toList.map (renderInline ctxt))
      let desc := String.intercalate "\n\n" (item.desc.toList.map (renderBlock ctxt))
      s!"{term}\n:   {desc.replace "\n" "\n    "}"
    String.intercalate "\n\n" rendered
  | .blockquote items =>
    let body := String.intercalate "\n\n" (items.toList.map (renderBlock ctxt))
    indentLines "> " body
  | .concat xs =>
    String.intercalate "\n\n" (xs.toList.map (renderBlock ctxt) |>.filter (!·.isEmpty))
  | .other container xs =>
    renderCustomBlock ctxt container xs

where
  renderCustomBlock (ctxt : RenderContext) (container : Manual.Block) (xs : Array (Block Manual)) : String :=
    let n := container.name
    if n == `Verso.Genre.Manual.Block.paragraph then
      String.intercalate "\n\n" (xs.toList.map (renderBlock ctxt) |>.filter (!·.isEmpty))
    else if n == `Verso.Genre.Manual.Block.lean
         || n == `Verso.Genre.Manual.ExternalLean.Block.lean
         || n == `Verso.Genre.Manual.InlineLean.Block.lean
         || n == `Verso.Genre.Manual.Block.signature
         || n == `FPLean.Block.leanEvalSteps then
      match extractHighlightedCode container.data with
      | some code =>
        let code := code.trimAsciiEnd.toString
        let fence := codeFence code
        s!"{fence}lean\n{code}\n{fence}"
      | none =>
        String.intercalate "\n\n" (xs.toList.map (renderBlock ctxt) |>.filter (!·.isEmpty))
    else if n == `Verso.Genre.Manual.Block.leanOutput
         || n == `Verso.Genre.Manual.ExternalLean.Block.leanOutput
         || n == `Verso.Genre.Manual.InlineLean.Block.leanOutput
         || n == `Verso.Genre.Manual.Block.syntaxError then
      match extractLeanMessage container.data with
      | some (sev, msg) =>
        let msg := msg.trimAsciiEnd.toString
        let fence := codeFence msg
        if ctxt.config.useCallouts then
          s!"::: \{.{calloutKind sev} title=\"{calloutTitle sev}\" collapse=\"false\"}\n{fence}text\n{msg}\n{fence}\n:::"
        else
          s!"{fence}text\n{msg}\n{fence}"
      | none =>
        String.intercalate "\n\n" (xs.toList.map (renderBlock ctxt) |>.filter (!·.isEmpty))
    else if n == `FPLean.Block.shellCommand then
      let body := String.intercalate "\n\n" (xs.toList.map (renderBlock ctxt) |>.filter (!·.isEmpty))
      match container.data with
      | .arr items =>
        match (items[0]? : Option Json) with
        | some (.str cmd) =>
          let cmdBlock := s!"```bash\n$ {cmd}\n```"
          if body.isEmpty then cmdBlock else s!"{cmdBlock}\n\n{body}"
        | _ => body
      | _ => body
    else if n == `Verso.Genre.Manual.Block.draft then
      let body := String.intercalate "\n\n" (xs.toList.map (renderBlock ctxt) |>.filter (!·.isEmpty))
      s!"::: \{.callout-note title=\"Draft\"}\n{body}\n:::"
    else
      String.intercalate "\n\n" (xs.toList.map (renderBlock ctxt) |>.filter (!·.isEmpty))

/-- Verso's original slug / filename component for a `Part Manual` (matches `Link.path`). -/
def partSlug (part : Part Manual) : String :=
  part.metadata.bind (·.file) |>.getD (part.titleString.sluggify.toString)

/-- Convert an arbitrary string into a clean kebab-case filename stem. -/
def cleanSlugStr (s : String) : String := Id.run do
  let mut out : List Char := []
  let mut prevDash := true
  for c in s.toList do
    if c.isAlphanum then
      out := c.toLower :: out
      prevDash := false
    else if !prevDash then
      out := '-' :: out
      prevDash := true
  let trimmed := match out with
    | '-' :: rest => rest
    | other => other
  let res := String.ofList trimmed.reverse
  if res.isEmpty then "section" else res

/-- Clean Quarto filename stem for a `Part Manual`, preferring `file`, then `tag`, then cleaned title. -/
def cleanPartSlug (part : Part Manual) : String :=
  match part.metadata.bind (·.file) with
  | some f => f
  | none =>
    match part.metadata.bind (·.tag) with
    | some t => cleanSlugStr t
    | none => cleanSlugStr part.titleString

/-- Get the HTML/Quarto anchor ID for a `Part Manual`, if any. -/
def partAnchor (externalTags : Std.HashMap InternalId Verso.Multi.Link) (part : Part Manual) : Option String :=
  (part.metadata.bind (·.id)).bind (fun id => externalTags[id]?.map (·.htmlId.toString))
  <|> part.metadata.bind (·.tag)

/-- Render a `Part Manual` (and any non-split subParts) into Quarto Markdown body (without YAML frontmatter). -/
partial def renderPartBody (ctxt : RenderContext) (part : Part Manual) (includeSubparts : Bool) (isRoot : Bool := false) : String := Id.run do
  let mut chunks : Array String := #[]
  if !isRoot then
    let hashes := repeatChar '#' (max 1 (min 6 ctxt.headerLevel))
    let title := String.join (part.title.toList.map (renderInline ctxt))
    let isNumbered := part.metadata.map (·.number) |>.getD true
    let unnumberedAttr := if isNumbered then "" else ".unnumbered"
    let idAttr := match partAnchor ctxt.externalTags part with
      | some id => s!"#{id}"
      | none => ""
    let attrs := [idAttr, unnumberedAttr].filter (!·.isEmpty)
    let attrStr := if attrs.isEmpty then "" else s!" \{{String.intercalate " " attrs}}"
    chunks := chunks.push s!"{hashes} {title}{attrStr}"
  for blk in part.content do
    let s := renderBlock ctxt blk
    if !s.isEmpty then
      chunks := chunks.push s
  if includeSubparts then
    let subCtxt := { ctxt with headerLevel := ctxt.headerLevel + 1 }
    for sub in part.subParts do
      chunks := chunks.push (renderPartBody subCtxt sub true false)
  return String.intercalate "\n\n" chunks.toList

end Verso2Quarto
