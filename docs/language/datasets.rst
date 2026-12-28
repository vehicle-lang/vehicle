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

Datasets are declared as follows using the ``dataset`` keyword:

.. code-block:: agda

   dataset myDataset:
     type = Tensor Real [28, 28]

Datasets can be any type :code:`t` that can be constructed from the following
grammar:

.. code-block:: agda

   t ::= List r | Vector r n | Tensor Real ns | p | q
   r ::= t | Index n | Nat | Real

where :code:`n` is a known constant, :code:`ns` is a list of known constants,
:code:`p` is a :ref:`tensor record <tensor-records>` whose fields could
themselves be datasets, and :code:`q` is any other
:ref:`record <record-datasets>` whose fields all have types of the form :code:`r`.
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

As described above, datasets may contain :ref:`tensor records <tensor-records>`.
For example, given the following tensor record:

.. code-block:: agda

   tensor record Measurements:
     temperature : Real
     pressure    : Real
     humidity    : Real

a dataset of 1000 measurements can be declared as follows:

.. code-block:: agda

   dataset history:
     type = Vector Measurements 1000

As each ``Measurements`` record is represented by a tensor of type ``Tensor Real [3]``,
the implementation of the dataset is expected to be a tensor of type
``Tensor Real [1000, 3]``, where each row contains the values of the fields of
one record **in the order in which the fields are declared**.

.. _record-datasets:

Records with different types of fields
--------------------------------------

|backendall_full|

It is common for each entry of a dataset to contain several, related pieces of information,
e.g. an image and its label.
These can be represented by a :doc:`record <records>` whose fields have different
types, where each field could be the element of a ``List`` or ``Vector`` in a
dataset:

.. code-block:: agda

   record Example:
     image : Tensor Real [28, 28]
     label : Index 10

   dataset trainingData:
     type = List Example

   property robust:
     type = List Bool
     definition = foreach example in trainingData .
      robustAround example.image example.label

As the fields have different types, the values of each field are provided in a
separate file.
The name that each file is provided under is the name of the dataset, followed by a
``.`` and the name of the field, e.g.

.. code-block:: bash

   --dataset trainingData.image:images.idx --dataset trainingData.label:labels.idx

Each file should contain the values of its field for all of the examples, i.e. the type
of ``images.idx`` should be ``Vector (Tensor Real [28, 28]) n`` and that of
``labels.idx`` should be ``Vector (Index 10) n``.
Vehicle will report an error if the files contain different numbers of values.
If the type of a field is itself such a record, then its fields are also provided
separately, e.g. ``trainingData.metadata.weight``.

When calling a loss function or searching from Python, the value of such a dataset is
instead a sequence of dictionaries from the names of the fields to their values, e.g.
``[{"image": image1, "label": 3}, {"image": image2, "label": 7}]``.

Datasets of :ref:`tensor records <tensor-records>` are still provided as a single file,
and records with parameters or without any fields cannot be used in datasets.
