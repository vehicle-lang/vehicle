module

public import Mathlib.Data.Holor

/-!
This file provides a few axioms to reference ONNX files
with out actually doing anything with them.
-/

public section

namespace Vehicle.ONNX

axiom ONNXModel : Type

axiom static_readONNXFile (path : System.FilePath) : ONNXModel

axiom ONNXModel.toFun (model : ONNXModel) (α : Type*) (ds_in ds_out : List ℕ) :
    Holor α ds_in → Holor α ds_out

end Vehicle.ONNX
