# verso2quarto

Convert Lean 4 **Verso** (`VersoManual`) textbooks and documentation projects into standard **Quarto Book** projects (`_quarto.yml` + `.qmd` chapters).

## Architecture (Route A: Semantic Layer Export)

Instead of fragile regex parsing on `.lean` source files, `verso2quarto` operates on Verso's elaborated and traversed semantic AST (`Verso.Genre.Manual.SavedState`):

1. **Lean 4 / Verso Elaboration**: The target Verso book runs `manualMain --delay-html-multi <state.json>` to elaborate all `{include}` modules, expand custom Lean macros, resolve cross-references (`Inline.ref`), and extract Lean compiler examples/outputs (`SubVerso.Highlighting.Highlighted`).
2. **`verso2quarto-export` (Lean 4)**: Loads `SavedState` with full type safety (`Verso.Genre.Manual.Part Manual` + `TraverseState`) and renders:
   - `_quarto.yml` with nested `chapters:` / `part:` hierarchy
   - `.qmd` files with YAML/section anchors, relative `.qmd` cross-references, `lean` code blocks, Quarto callouts (`callout-note`, `callout-warning`, `callout-caution`) for Lean compiler outputs, footnotes, and `.aside` margin notes.
3. **`verso2quarto` (Python CLI)**: Orchestrates end-to-end conversion (`convert`) or direct conversion from a cached state file (`from-state`), and copies `static/` assets.

## Build

```bash
cd verso2quarto
lake build
```

## Usage

```bash
# End-to-end conversion from a Verso book directory
PYTHONPATH=verso2quarto/python python3 -m verso2quarto.cli convert upstream/fp-lean/book -o out/fp-lean

# Or directly from a saved Verso state JSON
PYTHONPATH=verso2quarto/python python3 -m verso2quarto.cli from-state state.json -o out/fp-lean
```

## License

This project is licensed under the **GNU General Public License v3.0 or later** (`GPL-3.0-or-later`). See [LICENSE](LICENSE) for the full license text.
