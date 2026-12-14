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

private partial def copyDirRecursive (src dst : System.FilePath) : IO Unit := do
  if !(← src.isDir) then return
  IO.FS.createDirAll dst
  for entry in ← src.readDir do
    let srcPath := entry.path
    let dstPath := dst / entry.fileName
    if ← srcPath.isDir then
      copyDirRecursive srcPath dstPath
    else
      let bytes ← IO.FS.readBinFile srcPath
      IO.FS.writeBinFile dstPath bytes

private def trimIdentToken (s : String) : String :=
  let s := s.trimAscii.toString
  if s.startsWith "«" then
    let rest := (s.drop 1).toString
    (rest.takeWhile (· != '»')).toString
  else
    (s.takeWhile fun c => c.isAlphanum || c == '_' || c == '\'' || c == '-').toString

private def detectLakeExe (bookDir : System.FilePath) : IO (Option String) := do
  let lakefileLean := bookDir / "lakefile.lean"
  if ← lakefileLean.pathExists then
    let text ← IO.FS.readFile lakefileLean
    for line in text.splitOn "\n" do
      let parts := line.splitOn "lean_exe "
      if parts.length > 1 then
        let tok := trimIdentToken parts[1]!
        if !tok.isEmpty then return some tok
    for line in text.splitOn "\n" do
      let parts := line.splitOn "package "
      if parts.length > 1 then
        let tok := trimIdentToken parts[1]!
        if !tok.isEmpty && (← (bookDir / "Main.lean").pathExists) then
          return some tok
  let lakefileToml := bookDir / "lakefile.toml"
  if ← lakefileToml.pathExists then
    let text ← IO.FS.readFile lakefileToml
    let mut inExe := false
    for line in text.splitOn "\n" do
      let t := line.trimAscii.toString
      if t.startsWith "[[" then
        inExe := t == "[[lean_exe]]"
      else if inExe && t.startsWith "name" then
        let parts := t.splitOn "\""
        if parts.length >= 2 then
          return some parts[1]!
  return none

private def printUsage : IO Unit := do
  IO.println "Usage:"
  IO.println "  verso2quarto-export <state.json> <output-dir> [--depth N] [--no-callouts] [--title TITLE]"
  IO.println "  verso2quarto-export convert <book-dir> <output-dir> [--exe NAME] [--keep-state FILE] [--depth N] [--no-callouts] [--title TITLE]"

private partial def parseArgs (args : List String) (pos : Array String := #[])
    (depth : Nat := 1) (useCallouts : Bool := true) (title? : Option String := none)
    (exeName? : Option String := none) (keepState? : Option System.FilePath := none) :
    Except String (Array String × ExportConfig × Option String × Option System.FilePath) :=
  match args with
  | [] =>
    if pos.size < 2 then
      .error "Missing required arguments: <input> and <output-dir>"
    else
      .ok (pos, {
        outputDir := pos[1]!
        splitDepth := depth
        useCallouts := useCallouts
        titleOverride? := title?
      }, exeName?, keepState?)
  | "--depth" :: nStr :: rest =>
    match nStr.toNat? with
    | some n => parseArgs rest pos n useCallouts title? exeName? keepState?
    | none => .error s!"Invalid --depth value: {nStr}"
  | "--no-callouts" :: rest =>
    parseArgs rest pos depth false title? exeName? keepState?
  | "--title" :: t :: rest =>
    parseArgs rest pos depth useCallouts (some t) exeName? keepState?
  | "--exe" :: e :: rest =>
    parseArgs rest pos depth useCallouts title? (some e) keepState?
  | "--keep-state" :: s :: rest =>
    parseArgs rest pos depth useCallouts title? exeName? (some s)
  | arg :: rest =>
    if arg.startsWith "-" then
      .error s!"Unknown option: {arg}"
    else
      parseArgs rest (pos.push arg) depth useCallouts title? exeName? keepState?

def main (args : List String) : IO UInt32 := do
  if args.contains "-h" || args.contains "--help" then
    printUsage
    return 0
  if let "convert" :: rest := args then
    match parseArgs rest with
    | .error err =>
      IO.eprintln s!"Error: {err}"
      printUsage
      return 1
    | .ok (pos, config, exeName?, keepState?) =>
      let bookDir : System.FilePath := pos[0]!
      let exe ← match exeName? with
        | some e => pure e
        | none => match ← detectLakeExe bookDir with
          | some e => pure e
          | none => throw <| .userError s!"Could not detect `lean_exe` in {bookDir}; pass --exe <name>."
      IO.FS.createDirAll config.outputDir
      let absOut ← IO.FS.realPath config.outputDir
      let stateFile := keepState?.getD (absOut / ".verso-state.json")
      if let some p := stateFile.parent then IO.FS.createDirAll p
      let absStateDir ← IO.FS.realPath (stateFile.parent.getD ".")
      let absState := absStateDir / (stateFile.fileName.getD "verso-state.json")
      let tmpOut := absOut / ".verso-tmp"
      let out ← IO.Process.output {
        cmd := "lake"
        args := #["exe", exe, "--delay-html-multi", absState.toString, "--without-html-single", "--without-tex", "--output", tmpOut.toString]
        cwd := some bookDir
      }
      if out.exitCode != 0 then
        throw <| .userError s!"`lake exe {exe}` failed:\n{out.stdout}\n{out.stderr}"
      let (text, externalTags) ← loadStateResilient absState
      exportDocument config text externalTags
      if ← (bookDir / "static").isDir then
        copyDirRecursive (bookDir / "static") (config.outputDir / "static")
      if ← tmpOut.isDir then IO.FS.removeDirAll tmpOut
      IO.println s!"Exported Quarto book to {config.outputDir}"
      return 0

  match parseArgs args with
  | .error err =>
    IO.eprintln s!"Error: {err}"
    printUsage
    return 1
  | .ok (pos, config, _, _) =>
    let (text, externalTags) ← loadStateResilient pos[0]!
    exportDocument config text externalTags
    IO.println s!"Exported Quarto book to {config.outputDir}"
    return 0
