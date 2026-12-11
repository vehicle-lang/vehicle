Datasets
========

|backendall_full|

.. contents::
   :depth: 1
   :local:

Dataset declarations allow specifications to reference external data at scale,
without having to replicate it manually in the specification.

Basics
------

Datasets are declared as follows using the ``@dataset`` annotation:

.. code-block:: agda

   @dataset
   myDataset : Tensor Real [28, 28]

Datasets can be any type :code:`t` that can be constructed from the following
grammar:

.. code-block:: agda

   t ::= List r | Vector r n | Tensor Real ns | p
   r ::= t | Index n | Nat | Real

where :code:`n` is a known constant, :code:`ns` is a list of known constants
and :code:`p` is a record annotated with ``@tensor`` (see :ref:`tensor records <tensor-records>`).
Note that tensors in datasets must contain real numbers, whereas lists and
vectors may also contain natural numbers and indices.

Once declared, datasets can be used as any other named ``List``, ``Vector`` or ``Tensor``
would be, e.g.

.. code-block:: agda

   forall x in myDataset . robustAround x

Supported formats
-----------------

The actual implementation of the dataset is provided when using the
specification during training or verification.

At the moment only the ``IDX`` format is supported, and dataset files must have
the ``.idx`` file extension.
IDX is the simple binary format originally used to distribute the MNIST dataset.
An IDX file consists of a header, which gives the type of the elements and the size
of each dimension, followed by the elements themselves.

There are numerous libraries for converting datasets into this format:

- Python - https://github.com/ivanyu/idx2numpy
- C++ - https://github.com/JohnnyVM/idx-library
- Haskell - https://hackage.haskell.org/package/mnist-idx

If you would be interested in other formats being supported, please get in touch.

Tensor records in datasets
--------------------------

|backendall_full|

As described above, datasets may contain records annotated with ``@tensor``.
For example, given the following record:

.. code-block:: agda

   @tensor
   record Measurements where
     { temperature : Real
     , pressure    : Real
     , humidity    : Real
     }

a dataset of 1000 measurements can be declared as follows:

.. code-block:: agda

   @dataset
   history : Vector Measurements 1000

As each ``Measurements`` record is represented by a tensor of type ``Tensor Real [3]``,
the implementation of the dataset is expected to be a tensor of type
``Tensor Real [1000, 3]``, where each row contains the values of the fields of
one record **in the order in which the fields are declared**.

Multiple, related datasets
--------------------------

Notice that the type restrictions on datasets means that you can't currently
have heterogeneously-typed data within a single dataset.
However, a common use case for heterogenous datasets is to import a training
dataset with both training examples and training labels.

An explanation of how to achieve this with inferrable parameters is given in
the parameters documentation.
