Parameters
==========

.. contents::
   :depth: 1
   :local:

There are several reasons that one might want to set the value of
a constant at compile time rather than when writing the spec. For example,
the value may not be known ahead of time, or you might want to reuse the
same spec with multiple different values e.g. assign different values
for epsilon in a robustness specification.

Explicit Parameters
-------------------

|backendall_full|

Parameters can be declared using the ``parameter`` keyword as follows:

.. code-block:: agda

   parameter epsilon:
     type = Real

Parameters can be of the following types: :code:`Bool`, :code:`Index n`,
:code:`Nat` and :code:`Real`.

Similar to networks and datasets, parameters are passed in at compile time via
the :code:`--parameter` command line option. For example setting :code:`epsilon` to
the value :code:`0.1` can be achieved using :code:`--parameter epsilon:0.1`.

Inferable Parameters
--------------------

| |backendloss_part| (:ref:`⤴ <loading-declarations>`)
| |backendverification_full|
| |backendagda_full|
| |backendrocq_full|
| |backendimandra_full|
| |backendisabelle_full|

Sometimes the value of the parameter can be inferred from other parts of the
specification, but is still inconvenient to pass in at compile time.
For example, a common scenario is that the specification contains two datasets,
one that contains the training or test inputs, and one that contains the
corresponding outputs.
It is important to guarantee that the two datasets have the same size in their
first dimension, but you don't want to specify the size upfront as you may add
some more data later.

The solution in this case is to set the ``inferable`` option on the parameter as follows:

.. code-block:: agda

   parameter n:
     type = Nat
     inferable = True

   dataset trainingInputs:
     type = Tensor Real [n, 10]

   dataset trainingOutputs:
     type = Tensor Real [n, 3]

Inferable parameters must be of type :code:`Nat`.
Unlike normal parameters, inferable parameters cannot be passed in at the
command line using the ``--parameter`` option.
Instead the compiler will try to automatically infer their value.

The value can also be inferred from a network, by using the parameter as a
dimension of one of the network's input or output tensors:

.. code-block:: agda

   parameter inputSize:
     type = Nat
     inferable = True

   network classifier:
     input features:
       type = Tensor Real [inputSize]
     output scores:
       type = Tensor Real [10]

The compiler reads the size from the shape stored in the network's ONNX file.
The shape in the file may have extra dimensions at the start that are not in the
specification, as long as each is either of size 1 or not fixed (e.g. the batch
size). For example, if the input of ``classifier`` has shape ``[batch_size, 50]``
or ``[1, 1, 50]`` then the compiler will deduce that the value of ``inputSize`` is
50, but compilation will fail if it has shape ``[1, 28, 28]``.

The loss backend cannot currently infer the values of parameters, and so they must
be passed as arguments to the loss functions.
