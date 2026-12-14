import Lake
open Lake DSL

package verso2quarto where
  version := v!"0.1.0"

require verso from git "https://github.com/leanprover/verso.git"@"a40afc8c44badcc1e58f060ec70a2aa5cb6243c6"

@[default_target]
lean_lib Verso2Quarto where
  srcDir := "lean"

@[default_target]
lean_exe «verso2quarto-export» where
  srcDir := "lean"
  root := `Main
