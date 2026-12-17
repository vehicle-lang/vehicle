## Network contents

The following were exported from PyTorch 2.9 using `torch.onnx.export` with `dynamo=False`:

- batched.onnx: `Linear(3, 6)`, with a dynamic first dimension called `batch_size`
- initialisersAsInputs.onnx: `Linear(300, 2)`, exported using `keep_initializers_as_inputs=True`, so that its weights are also listed as inputs as in older versions of the ONNX format
- multipleInputsAndOutputs.onnx: the function `(x, y) -> (Linear(3, 2)(x), Linear(5, 2)(y))`

The following was exported from TensorFlow:

- tensorflow.onnx: a copy of the network for the golden test `issues/issue714`
