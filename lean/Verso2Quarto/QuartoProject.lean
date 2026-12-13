import VersoManual
import Verso2Quarto.Config
import Verso2Quarto.Adapter
import Verso2Quarto.Adapters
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
  else
    -- Non-split subParts live inside the current file (`cleanComps`), while their
    -- Verso `Link.path` may still include deeper segments if saved at higher htmlDepth.
    for sub in part.subParts do
      m := buildPathMapAux (versoComps.push (partSlug sub)) cleanComps 0 sub m
  return m

/-- Build mapping from Verso's internal `Link.path` to clean Quarto `.qmd` path components. -/
def buildPathMap (root : Part Manual) (splitDepth : Nat) : Std.HashMap (Array String) (Array String) :=
  buildPathMapAux #[] #[] splitDepth root {}

private partial def emitPartTree
    (config : ExportConfig)
    (externalTags : Std.HashMap InternalId Verso.Multi.Link)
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
    externalTags := externalTags
    currentFile := cleanComps
    pathMap := pathMap
    headerLevel := 1
    adapters := defaultAdapters
  }

  let content ←
    if !splitChildren && config.includeSections && !isRoot && !part.subParts.isEmpty then
      let introBody := renderPartBody ctxt part false false
      let mut chunks : Array String := if introBody.isEmpty then #[] else #[introBody]
      let mut usedSub : Std.HashSet String := {}
      let subCtxt := { ctxt with headerLevel := 2 }
      for sub in part.subParts do
        let baseSub := cleanPartSlug sub
        let mut sSlug := baseSub
        let mut idx := 2
        while usedSub.contains sSlug do
          sSlug := s!"{baseSub}-{idx}"
          idx := idx + 1
        usedSub := usedSub.insert sSlug
        let subFileName := s!"_{sSlug}.qmd"
        let subRelComps := cleanComps.push subFileName
        let subRelPath := String.intercalate "/" subRelComps.toList
        let subFullPath := subRelComps.foldl (· / ·) config.outputDir
        ensureParentDir subFullPath
        let subBody := renderPartBody subCtxt sub true false
        IO.FS.writeFile subFullPath s!"{subBody}\n"
        chunks := chunks.push s!"\{\{< include {subRelPath} >}}"
      pure (String.intercalate "\n\n" chunks.toList ++ "\n")
    else
      let body := renderPartBody ctxt part (!splitChildren) isRoot
      if isRoot then
        let title := config.titleOverride?.getD part.titleString
        pure s!"# {title} \{.unnumbered}\n\n{body}\n"
      else
        pure s!"{body}\n"

  IO.FS.writeFile fullPath content

  if splitChildren then
    let mut children : Array ChapterEntry := #[]
    for sub in part.subParts do
      let subVersoComps := versoComps.push (partSlug sub)
      let child ← emitPartTree config externalTags pathMap subVersoComps (depth - 1) false sub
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

/-- Export a `Part Manual` and `externalTags` map to a Quarto Book directory. -/
def exportDocument
    (config : ExportConfig)
    (text : Part Manual)
    (externalTags : Std.HashMap InternalId Verso.Multi.Link) : IO Unit := do
  IO.FS.createDirAll config.outputDir
  let pathMap := buildPathMap text config.splitDepth
  let rootEntry ← emitPartTree config externalTags pathMap #[] config.splitDepth true text
  let quartoYml := renderQuartoYml config text rootEntry
  IO.FS.writeFile (config.outputDir / "_quarto.yml") quartoYml

/-- Export a `SavedState` (`Part Manual` + `Manual.TraverseState`) to a Quarto Book directory. -/
def exportSavedState (config : ExportConfig) (saved : Manual.SavedState) : IO Unit :=
  exportDocument config saved.text saved.traverseState.externalTags

end Verso2Quarto
