import Verso2Quarto

open Lean (Json FromJson)
open Verso.Doc (Part)
open Verso.Genre (Manual)
open Verso.Genre.Manual (InternalId)
open Verso2Quarto

/-- Load `Part Manual` and `externalTags` resiliently, tolerating minor `TraverseState` schema differences across Verso versions. -/
private def loadStateResilient (file : System.FilePath) :
    IO (Part Manual × Std.HashMap InternalId Verso.Multi.Link) := do
  let raw ← IO.FS.readFile file
  let json ← match Json.parse raw with
    | .ok j => pure j
    | .error e => throw <| .userError s!"Error parsing {file}: {e}"
  let textJson ← match json.getObjVal? "text" with
    | .ok j => pure j
    | .error e => throw <| .userError s!"Missing 'text' in {file}: {e}"
  let text ← match FromJson.fromJson? (α := Part Manual) textJson with
    | .ok t => pure t
    | .error e => throw <| .userError s!"Error deserializing 'text' from {file}: {e}"
  let externalTags : Std.HashMap InternalId Verso.Multi.Link := Id.run do
    let mut m : Std.HashMap InternalId Verso.Multi.Link := {}
    if let .ok ts := json.getObjVal? "traverseState" then
      if let .ok (.arr entries) := ts.getObjVal? "externalTags" then
        for entry in entries do
          if let (.ok k, .ok v) := (entry.getObjValAs? InternalId "key", entry.getObjValAs? Verso.Multi.Link "value") then
            m := m.insert k v
    return m
  return (text, externalTags)

private def printUsage : IO Unit := do
  IO.println "Usage: verso2quarto-export <state.json> <output-dir> [--depth N] [--no-callouts] [--title TITLE]"

private partial def parseArgs (args : List String) (pos : Array String := #[])
    (depth : Nat := 1) (useCallouts : Bool := true) (title? : Option String := none) :
    Except String (System.FilePath × ExportConfig) :=
  match args with
  | [] =>
    if pos.size < 2 then
      .error "Missing required arguments: <state.json> and <output-dir>"
    else
      .ok (pos[0]!, {
        outputDir := pos[1]!
        splitDepth := depth
        useCallouts := useCallouts
        titleOverride? := title?
      })
  | "--depth" :: nStr :: rest =>
    match nStr.toNat? with
    | some n => parseArgs rest pos n useCallouts title?
    | none => .error s!"Invalid --depth value: {nStr}"
  | "--no-callouts" :: rest =>
    parseArgs rest pos depth false title?
  | "--title" :: t :: rest =>
    parseArgs rest pos depth useCallouts (some t)
  | arg :: rest =>
    if arg.startsWith "-" then
      .error s!"Unknown option: {arg}"
    else
      parseArgs rest (pos.push arg) depth useCallouts title?

def main (args : List String) : IO UInt32 := do
  if args.contains "-h" || args.contains "--help" then
    printUsage
    return 0
  match parseArgs args with
  | .error err =>
    IO.eprintln s!"Error: {err}"
    printUsage
    return 1
  | .ok (stateFile, config) =>
    let (text, externalTags) ← loadStateResilient stateFile
    exportDocument config text externalTags
    IO.println s!"Exported Quarto book to {config.outputDir}"
    return 0
