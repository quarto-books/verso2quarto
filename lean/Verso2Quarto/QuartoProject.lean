import VersoManual
import Verso2Quarto.Config
import Verso2Quarto.Render

namespace Verso2Quarto

open Verso.Doc
open Verso.Genre (Manual)
open Verso.Genre.Manual

/-- Tree node representing generated `.qmd` files for `_quarto.yml` generation. -/
inductive ChapterEntry where
  | file (relPath : String)
  | part (relPath : String) (children : Array ChapterEntry)

private partial def formatChapterEntry (indent : Nat) : ChapterEntry → List String
  | .file p =>
    let pad := String.ofList (List.replicate indent ' ')
    [s!"{pad}- {p}"]
  | .part p children =>
    let pad := String.ofList (List.replicate indent ' ')
    let header := s!"{pad}- part: {p}"
    if children.isEmpty then
      [s!"{pad}- {p}"]
    else
      let subHeader := s!"{pad}  chapters:"
      let subLines := children.toList.flatMap (formatChapterEntry (indent + 4))
      [header, subHeader] ++ subLines

private def ensureParentDir (file : System.FilePath) : IO Unit := do
  if let some parent := file.parent then
    IO.FS.createDirAll parent

private partial def buildPathMapAux
    (versoComps : Array String)
    (cleanComps : Array String)
    (depth : Nat)
    (part : Part Manual)
    (acc : Std.HashMap (Array String) (Array String)) :
    Std.HashMap (Array String) (Array String) := Id.run do
  let mut m := acc.insert versoComps cleanComps
  let splitChildren := depth > 0 && !part.subParts.isEmpty && part.htmlSplit != .never
  if splitChildren then
    let mut used : Std.HashSet String := {}
    for sub in part.subParts do
      let vSlug := partSlug sub
      let baseSlug := cleanPartSlug sub
      let mut cSlug := baseSlug
      let mut idx := 2
      while used.contains cSlug do
        cSlug := s!"{baseSlug}-{idx}"
        idx := idx + 1
      used := used.insert cSlug
      m := buildPathMapAux (versoComps.push vSlug) (cleanComps.push cSlug) (depth - 1) sub m
  return m

/-- Build mapping from Verso's internal `Link.path` to clean Quarto `.qmd` path components. -/
def buildPathMap (root : Part Manual) (splitDepth : Nat) : Std.HashMap (Array String) (Array String) :=
  buildPathMapAux #[] #[] splitDepth root {}

private partial def emitPartTree
    (config : ExportConfig)
    (state : Manual.TraverseState)
    (pathMap : Std.HashMap (Array String) (Array String))
    (versoComps : Array String)
    (depth : Nat)
    (isRoot : Bool)
    (part : Part Manual) : IO ChapterEntry := do
  let cleanComps := pathMap[versoComps]?.getD versoComps
  let splitChildren := depth > 0 && !part.subParts.isEmpty && part.htmlSplit != .never
  let relComps := qmdPathFromRoot cleanComps
  let relPath := String.intercalate "/" relComps.toList
  let fullPath := relComps.foldl (· / ·) config.outputDir
  ensureParentDir fullPath

  let ctxt : RenderContext := {
    config := config
    state := state
    currentFile := cleanComps
    pathMap := pathMap
    headerLevel := 1
  }

  let body := renderPartBody ctxt part (!splitChildren) isRoot
  let content :=
    if isRoot then
      let title := config.titleOverride?.getD part.titleString
      s!"# {title} \{.unnumbered}\n\n{body}\n"
    else
      s!"{body}\n"

  IO.FS.writeFile fullPath content

  if splitChildren then
    let mut children : Array ChapterEntry := #[]
    for sub in part.subParts do
      let subVersoComps := versoComps.push (partSlug sub)
      let child ← emitPartTree config state pathMap subVersoComps (depth - 1) false sub
      children := children.push child
    return .part relPath children
  else
    return .file relPath

/-- Build `_quarto.yml` contents from root metadata and chapter entries. -/
def renderQuartoYml (config : ExportConfig) (root : Part Manual) (rootEntry : ChapterEntry) : String :=
  let title := config.titleOverride?.getD root.titleString
  let authors := root.metadata.map (·.authors) |>.getD []
  let authorLines :=
    match authors with
    | [] => []
    | [a] => [s!"  author: {yamlQuote a}"]
    | xs => ["  author:"] ++ xs.map (s!"    - {yamlQuote ·}")
  let dateLines :=
    match root.metadata.bind (·.date) with
    | some d => [s!"  date: {yamlQuote d}"]
    | none => []
  let chapterEntries : List ChapterEntry :=
    match rootEntry with
    | .file p => [.file p]
    | .part p children => (.file p) :: children.toList
  let chapterLines := chapterEntries.flatMap (formatChapterEntry 4)

  let lines :=
    [ "project:"
    , "  type: book"
    , ""
    , "book:"
    , s!"  title: {yamlQuote title}"
    ] ++ authorLines ++ dateLines ++
    [ "  chapters:" ] ++ chapterLines ++
    [ ""
    , "format:"
    , "  html:"
    , "    theme: cosmo"
    , "    toc: true"
    ]
  String.intercalate "\n" lines ++ "\n"

/-- Export a `SavedState` (`Part Manual` + `Manual.TraverseState`) to a Quarto Book directory. -/
def exportSavedState (config : ExportConfig) (saved : Manual.SavedState) : IO Unit := do
  IO.FS.createDirAll config.outputDir
  let pathMap := buildPathMap saved.text config.splitDepth
  let rootEntry ← emitPartTree config saved.traverseState pathMap #[] config.splitDepth true saved.text
  let quartoYml := renderQuartoYml config saved.text rootEntry
  IO.FS.writeFile (config.outputDir / "_quarto.yml") quartoYml

end Verso2Quarto
