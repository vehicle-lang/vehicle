Networks
========

|backendall_full|

.. contents::
   :depth: 1
   :local:

Basics
------

Networks are declared using the ``network`` keyword, followed by a description of
the input and the output of the network.
For example, the following declares a network ``myNetwork`` which takes
a 2-dimension tensor of size 28 x 28 and returns a vector of 10 reals:

.. code-block:: agda

   network myNetwork:
     input image:
       type = Tensor Real [28, 28]
     output scores:
       type = Tensor Real [10]

In the rest of the specification ``myNetwork`` can then be used as a function of type
``Tensor Real [28, 28] -> Tensor Real [10]``.
The names of the input and the output (i.e. ``image`` and ``scores``) are for documentation
only, unless the network has :ref:`several inputs or outputs <multiple-inputs-and-outputs>`.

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
to which quantity, it is often clearer to describe the input using a
:ref:`tensor record <tensor-records>`, e.g.

.. code-block:: agda

   tensor record Measurements:
     temperature : Real
     pressure    : Real
     humidity    : Real

   tensor record Forecast:
     rain : Real
     sun  : Real

   network predict:
     input measurements:
       type = Measurements
     output forecast:
       type = Forecast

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

   property noRainWhenDry:
     type = Bool
     definition = forall x . dryLower <= x <= dryUpper => (predict x).rain <= 0.1

.. _multiple-inputs-and-outputs:

Multiple inputs and outputs
---------------------------

| |backendloss_easy|
| |backendverification_part|
| |backendagda_full|
| |backendrocq_full|
| |backendimandra_full|
| |backendisabelle_full|

Networks with multiple inputs or outputs are declared by listing each of them.
The type of each must be either a tensor or a :ref:`tensor record <tensor-records>`.
For example, the following declares a network that takes both an image and
some metadata about the image, and returns both a score and a classification:

.. code-block:: agda

   tensor record Metadata:
     brightness : Real
     contrast   : Real

   network myNetwork:
     input image:
       type = Tensor Real [28, 28]
     input meta:
       type = Metadata
     output score:
       type = Real
     output labels:
       type = Tensor Real [10]

If a network has more than one input, then Vehicle generates a :doc:`record <records>`
type with one field for each of the inputs, whose name is the name of the network followed
by ``'Input``. Likewise, if it has more than one output, then it generates a record type whose
name ends in ``'Output``. The network is then a function between these types.
For example, ``myNetwork`` above has type ``myNetwork'Input -> myNetwork'Output``,
where the generated types are equivalent to:

.. code-block:: agda

   record myNetwork'Input:
     image : Tensor Real [28, 28]
     metadata : Metadata

   record myNetwork'Output:
     score  : Real
     labels : Tensor Real [10]

Only the names of generated types may contain an apostrophe, so you cannot write such declarations
yourself. The types can otherwise be used in the same way as any other record, e.g.

.. code-block:: agda

   validInput : myNetwork'Input -> Bool
   validInput x =
     (forall i j . 0 <= x.image ! i ! j <= 1) and
     0 <= x.metadata.brightness <= 1 and
     0 <= x.metadata.contrast <= 1

   property scorePositive:
     definition = forall x . validInput x => (myNetwork x).score >= 0

As with the fields of any other record, the names of the inputs and outputs of such a network
cannot be reused by other declarations or by the inputs and outputs of other networks.

Alternatively, if the network has a single ``input`` (or ``output``) whose type is a
record that you have declared yourself, then the network is also treated as having one input
(or output) for each field of the record. This is useful when several networks have the same inputs.

The inputs and outputs are matched up with those of the
network implementation **in the order in which they are declared**,
and not by name. For example, in the network above, ``image`` must be the first
input of the network and ``meta`` must be the second input.
Vehicle does not currently check this, so it is the responsibility of the user
to ensure that the order matches the network implementation.

Note that a tensor record is treated as a single input (or output) of the
network, rather than one per field.

Certain solvers may not support networks with multiple inputs or outputs.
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
implementation has can be declared using the ``batchDimensions`` option:

.. code-block:: agda

   network myNetwork:
     batchDimensions = 1
     input image:
       type = Tensor Real [28, 28]
     output scores:
       type = Tensor Real [10]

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
