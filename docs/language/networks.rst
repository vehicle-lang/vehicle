Networks
========

|backendall_full|

.. contents::
   :depth: 1
   :local:

Basics
------

Networks are declared by adding a ``@network`` annotation to a function
declaration.
For example, the following declares a network ``myNetwork`` which takes
a 2-dimension tensor of size 28 x 28 and returns a vector of 10 reals:

.. code-block:: agda

   @network
   myNetwork : Tensor Real [28, 28] -> Tensor Real [10]

Note that although no implementation for the network is provided directly in the
specification, ``myNetwork`` can still be used in the specification as any other
declared function would be.

This follows the Vehicle philosophy that specifications should independent of
any particular network, and should be able to be used to train/test/verify a
range of candidate networks implementations.

An implementation of a given network in the specification is passed in at
compile time via the ``--network`` command line option.
For example, you can provide a concrete implementation ``path/to/network/network.onnx``
for ``myNetwork`` by passing ``--network myNetwork:path/to/network/network.onnx``.

Tensor records as inputs and outputs
------------------------------------

|backendall_full|

The inputs and outputs of a network often consist of a number of different
quantities, each with their own meaning, which are stored together in a single tensor.
For example, a network that predicts the weather might take a temperature,
a pressure and a humidity as input.
Rather than having to remember which index of the input tensor corresponds
to which quantity, it is often clearer to describe the input using a record
annotated with ``@tensor`` (see :ref:`tensor records <tensor-records>`), e.g.

.. code-block:: agda

   @tensor
   record Measurements where
     { temperature : Real
     , pressure    : Real
     , humidity    : Real
     }

   @tensor
   record Forecast where
     { rain : Real
     , sun  : Real
     }

   @network
   predict : Measurements -> Forecast

The network implementation is then expected to take a tensor of type
``Tensor Real [3]`` and return a tensor of type ``Tensor Real [2]``,
where the entries correspond to the fields of the records **in the order in
which the fields are declared**, and not by name.
For example, in the network above, ``temperature`` must be the first entry of the input
tensor and ``rain`` must be the first entry of the output tensor.

The fields can then be accessed via the usual ``.`` notation, and bounds on the
inputs can be given using record comparisons, e.g.

.. code-block:: agda

   dryLower : Measurements
   dryLower = { temperature = -10, pressure = 0.9, humidity = 0.0 }

   dryUpper : Measurements
   dryUpper = { temperature = 40, pressure = 1.1, humidity = 0.1 }

   @property
   noRainWhenDry : Bool
   noRainWhenDry = forall x . dryLower <= x <= dryUpper => (predict x).rain <= 0.1

Multiple inputs and outputs
---------------------------

| |backendloss_easy|
| |backendverification_part|
| |backendagda_full|
| |backendrocq_full|
| |backendimandra_full|
| |backendisabelle_full|

Networks with multiple inputs or outputs are declared by using a record
with one field for each of the inputs or outputs.
Each field must be either a tensor or a record annotated with ``@tensor``.
For example, the following declares a network that takes both an image and
some metadata about the image, and returns both a score and a classification:

.. code-block:: agda

   @tensor
   record Metadata where
     { brightness : Real
     , contrast   : Real
     }

   record Input where
     { image : Tensor Real [28, 28]
     , meta  : Metadata
     }

   record Output where
     { score  : Real
     , labels : Tensor Real [10]
     }

   @network
   myNetwork : Input -> Output

The fields of the record are matched up with the inputs or outputs of the
network implementation **in the order in which the fields are declared**,
and not by name. For example, in the network above, ``image`` must be the first
input of the network and ``meta`` must be the second input.
Vehicle does not currently check this, so it is the responsibility of the user
to ensure that the order of the fields matches the network implementation.

Note that a record annotated with ``@tensor`` is treated as a single input (or output) of the
network, rather than one per field.

Networks with multiple inputs or outputs can currently only be verified using the
``VNNLibQueries`` query format, as the ``MarabouQueries`` format does not support them.
When training, the implementations of networks with multiple inputs take one argument
per input (see :doc:`../training`), and networks with multiple outputs are not yet supported.

.. _batch-dimensions:

Batch dimensions
----------------

Implementations of networks usually process several inputs at once, and so their
inputs and outputs have an extra *batch dimension* at the start.
For example, the actual implementation of ``myNetwork`` above might take an input of shape
``[batch_size, 28, 28]`` and return an output of shape ``[batch_size, 10]``.

As a specification describes the behaviour of the network on a single input, its type should
not include the batch dimension. Instead, the number of batch dimensions that the
implementation has can be declared using the ``batchDims`` option:

.. code-block:: agda

   @network(batchDims=1)
   myNetwork : Tensor Real [28, 28] -> Tensor Real [10]

The option does not change how the network is used in the specification, but
tells Vehicle what to expect from its implementation:

- When :doc:`verifying </verifying>` an ONNX network, Vehicle checks that every input and output in the file has
  exactly that many extra dimensions at the start of its shape, each of which must either be
  of size 1 or not fixed, and that the remaining dimensions match the type.

- When :doc:`training </training>` or searching for counter-examples, the Python
  implementation of the network is called with a batch containing a single input (e.g. of shape
  ``[1, 28, 28]``), and is expected to return a batch containing a single output
  (e.g. of shape ``[1, 10]``).

If the option is omitted then the shapes in the ONNX file are not checked, and
Python implementations are called without any batch dimensions.
