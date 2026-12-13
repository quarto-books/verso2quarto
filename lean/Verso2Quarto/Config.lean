namespace Verso2Quarto

/-- Configuration for exporting a Verso `Manual` document to a Quarto Book project. -/
structure ExportConfig where
  outputDir : System.FilePath
  /-- How many levels of `Part` to split into separate `.qmd` files (mirrors `RenderConfig.htmlDepth`). -/
  splitDepth : Nat := 2
  /-- Whether to emit Quarto callout blocks for Lean compiler output/errors. -/
  useCallouts : Bool := true
  /-- Optional book title override. -/
  titleOverride? : Option String := none
  deriving Repr, Inhabited

end Verso2Quarto
