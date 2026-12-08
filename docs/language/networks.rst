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

Multiple inputs and outputs
---------------------------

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
