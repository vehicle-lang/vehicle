module

public import Mathlib.Data.Holor

/-!
This file provides a few axioms to reference ONNX files
with out actually doing anything with them.

The idea is that instead of working with an opaque function and some axioms, you can
work with a `(static_readONNXFile path).toFun α ds_in ds_out`, and in that way you know
you are thinking of that file.

Additionally, this axioms could potentially some day be implemented.
-/

public section

namespace Vehicle.ONNX

/-- A type representing an ONNX model. -/
axiom ONNXModel (ins outs : List (List ℕ)) : Type

/-- Return the ONNX model for a given file path. -/
axiom static_readONNXFile (ins outs : List (List ℕ)) (path : System.FilePath) : ONNXModel ins outs

/-- Convert an ONNX model to a function from Holors to Holors. -/
axiom ONNXModel.toFun {i o : List ℕ} (model : ONNXModel [i] [o]) (α : Type*) [Inhabited α] :
    Holor α i → Holor α o

end Vehicle.ONNX
