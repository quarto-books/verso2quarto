# verso2quarto

Convert Lean 4 **Verso** (`VersoManual`) textbooks and documentation projects into standard **Quarto Book** projects (`_quarto.yml` + `.qmd` chapters) in pure Lean 4.

## Architecture (Route A: Semantic Layer Export)

Instead of fragile regex parsing on `.lean` source files, `verso2quarto` operates on Verso's elaborated and traversed semantic AST (`Verso.Genre.Manual.SavedState`):

1. **Lean 4 / Verso Elaboration**: The target Verso book runs `manualMain --delay-html-multi <state.json>` to elaborate all `{include}` modules, expand custom Lean macros, resolve cross-references (`Inline.ref`), and extract Lean compiler examples/outputs (`SubVerso.Highlighting.Highlighted`).
2. **`verso2quarto-export` (Pure Lean 4)**: Orchestrates the export end-to-end, loads `SavedState` with full type safety (`Verso.Genre.Manual.Part Manual` + `TraverseState`), copies `static/` assets, and renders:
   - `_quarto.yml` with nested `chapters:` / `part:` hierarchy
   - `.qmd` files with YAML/section anchors, relative `.qmd` cross-references, `lean` code blocks, Quarto callouts (`callout-note`, `callout-warning`, `callout-caution`) for Lean compiler outputs, footnotes, and `.aside` margin notes.

## Build

```bash
cd verso2quarto
lake build
```

## Usage

```bash
# End-to-end conversion from a Verso book directory
.lake/build/bin/verso2quarto-export convert upstream/fp-lean/book out/fp-lean

# Or directly from a saved Verso state JSON
.lake/build/bin/verso2quarto-export state.json out/fp-lean
```

## License

This project is licensed under the **Apache License 2.0** (`Apache-2.0`). See [LICENSE](LICENSE) for the full license text.
