[![PyPI](https://img.shields.io/pypi/v/vehicle-lang)](https://pypi.org/project/vehicle-lang/)
[![GitHub Workflow Status](https://github.com/vehicle-lang/vehicle/actions/workflows/ci.yml/badge.svg?event=merge_group)](https://github.com/vehicle-lang/vehicle/actions/workflows/ci.yml)
[![readthedocs status](https://readthedocs.org/projects/vehicle-lang/badge/?version=latest)](https://vehicle-lang.readthedocs.io/en/latest/)

# Vehicle

Vehicle is a system for embedding logical specifications into neural networks.
At its heart is the Vehicle specification language, a high-level, functional language for writing mathematically-precise specifications for your networks.

<!--
For example, the following simple
specification says that a network's output should be monotonically increasing with respect to
its third input.

This must be a direct link, because the same README is used on PyPI
![Example specification](https://github.com/vehicle-lang/vehicle/blob/dev/docs/example-spec.png?raw=true)
 -->

These specifications can then automatically be compiled down to loss functions to be
used when training your network.
After training, the same specification can be compiled down to queries for low-level neural network solvers which either prove that the specification holds or produce a counter-example. Such a proof is far better than simply testing, as you can prove that
the specification holds for _all_ inputs.
Verified specifications can also be exported to interactive theorem provers (ITPs)
such as Rocq, Isabelle/HOL and Agda.
This in turn allows for the formal verification of larger software systems
that use neural networks as subcomponents.
The generated ITP code is tightly linked to the actual deployed network, so changes
to the network will result in errors when checking the larger proof.

## Documentation

- [User manual](https://vehicle-lang.readthedocs.io/en/latest/)
- [Tutorial](https://vehicle-lang.github.io/tutorial/)

## Examples

Each of the following examples comes with an explanatory README file:

- [ACAS Xu](https://github.com/vehicle-lang/vehicle/blob/dev/examples/acasXu/) - The complete specification of the ACAS Xu collision avoidance system from the [Reluplex paper](https://arxiv.org/abs/1702.01135) in a single file.

- [Car controller](https://github.com/vehicle-lang/vehicle/blob/dev/examples/windController/) - A neural network controller that is formally proven to always keep a simple model of a car on the road in the face of noisy sensor data and an unpredictable cross-wind.

- [MNIST robustness](https://github.com/vehicle-lang/vehicle/blob/dev/examples/mnist-robustness/) - A classifier for the MNIST dataset that is proven to be robust around the images in the dataset.

In addition to the above, further examples of specifications can be found in the [test suite](https://github.com/vehicle-lang/vehicle/tree/dev/vehicle-compiler/tests/golden/specifications)
and the corresponding output of the Vehicle compiler can be found [here](https://github.com/vehicle-lang/vehicle/tree/dev/vehicle-compiler/tests/golden).

## Support

If you are interested in adding support for a particular format or tool
then open an issue on the [Issue Tracker](https://github.com/vehicle-lang/vehicle/issues)
to discuss it with us.

#### Neural network formats

- [ONNX](https://onnx.ai/)
- [TensorFlow](https://www.tensorflow.org/)
- [PyTorch](https://pytorch.org/)

#### Solver backends

- [VNNLIB 2.0](https://www.vnnlib.org/) compatible solvers
- [Marabou](https://github.com/NeuralNetworkVerification/Marabou)

#### Interactive Theorem Prover backends

- [Agda](https://agda.readthedocs.io/)
- [Rocq](https://rocq-prover.org/)
- [Isabelle](https://isabelle.in.tum.de/)
- [Imandra](https://www.imandra.ai/)

#### Dataset formats

- [IDX](http://yann.lecun.com/exdb/mnist/)

## Related papers

- [Vehicle's record-to-tensor coercions (in APLAS'26)](https://link.springer.com/chapter/10.1007/978-981-92-8387-3_12)
- [Vehicle ITP backend (in ICFP'26)](https://arxiv.org/abs/2605.02790)
- [Vehicle tool paper (in FCSD'25)](https://drops.dagstuhl.de/entities/volume/LIPIcs-volume-337)
- [Vehicle's type checker (in CPP'23)](https://laiv.uk/wp-content/uploads/2022/12/vehicle.pdf)
- [Vehicle's compilation to VNN-LIB queries](https://arxiv.org/abs/2402.01353)
