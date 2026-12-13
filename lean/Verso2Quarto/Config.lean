namespace Verso2Quarto

/-- Configuration for exporting a Verso `Manual` document to a Quarto Book project. -/
structure ExportConfig where
  outputDir : System.FilePath
  /-- How many levels of `Part` to split into separate `.qmd` files (1 = one file per chapter, preserving 1..N chapter numbering). -/
  splitDepth : Nat := 1
  /-- Whether to store each section inside a chapter as `_<section>.qmd` and include it via `{{< include >}}`. -/
  includeSections : Bool := true
  /-- Whether to emit Quarto callout blocks for Lean compiler output/errors. -/
  useCallouts : Bool := true
  /-- Optional book title override. -/
  titleOverride? : Option String := none
  deriving Repr, Inhabited

end Verso2Quarto
