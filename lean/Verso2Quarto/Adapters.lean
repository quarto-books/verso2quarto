import Verso2Quarto.Adapter
import Verso2Quarto.Adapters.FPLean
import Verso2Quarto.Adapters.TPiL

namespace Verso2Quarto

/-- Built-in book adapters, tried in order before falling back to `genericStructuralAdapter`. -/
def defaultAdapters : List Adapter :=
  [ Adapters.tpilAdapter
  , Adapters.fpLeanAdapter
  , genericStructuralAdapter
  ]

end Verso2Quarto
