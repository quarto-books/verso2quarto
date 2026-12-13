import Verso2Quarto

open Verso.Genre.Manual (SavedState)
open Verso2Quarto

private def printUsage : IO Unit := do
  IO.println "Usage: verso2quarto-export <state.json> <output-dir> [--depth N] [--no-callouts] [--title TITLE]"

private partial def parseArgs (args : List String) (pos : Array String := #[])
    (depth : Nat := 2) (useCallouts : Bool := true) (title? : Option String := none) :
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
    let saved ← SavedState.load stateFile
    exportSavedState config saved
    IO.println s!"Exported Quarto book to {config.outputDir}"
    return 0
