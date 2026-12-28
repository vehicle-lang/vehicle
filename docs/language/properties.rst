Properties
==========

.. contents::
   :depth: 1
   :local:

Single properties
-----------------

|backendall_full|

A property is any self-contained statement that you wish to check using Vehicle.
Properties are declared using the ``property`` keyword:

.. code-block:: agda

   property robust:
     type = Bool
     definition = forall x . f x ! 0 >= 0.0

The type of a property must be ``Bool``, ``List Bool``, ``Vector Bool n`` or ``Tensor Bool dims``.
It can be omitted if Vehicle can infer it from the definition. In the latter three cases, Vehicle will report the status of each
element of the ``List``, ``Vector`` or ``Tensor`` individually. Lists and vectors of properties can also be nested,
e.g. ``List (Vector Bool n)``.

Multiple properties
-------------------

|backendall_full|

Vehicle also supports properties that are lists, vectors or tensors of Booleans.
This is particularly useful when checking that a property holds over
every element of a dataset, e.g.

.. code-block:: agda

   dataset trainingDataset:
     type = Vector (Tensor Real [28, 28]) 100

   ...

   property robust:
     type = Vector Bool 100
     definition = foreach i . robustAround (trainingDataset ! i)

When this specification is passed to the verification backend, Vehicle will report the
verification status of each of the individual elements of the dataset.
This is in contrast to if a ``forall`` quantifier was used, e.g.

.. code-block:: agda

   property robust:
     type = Bool
     definition = forall i . robustAround (trainingDataset ! i)

where Vehicle would only report whether the network is robust around *all* the elements
in the dataset.

If the dataset is a ``List``, use ``foreach ... in ...`` to state a property of each
of its elements:

.. code-block:: agda

   dataset trainingDataset:
     type = List (Tensor Real [28, 28])

   ...

   property robust:
     type = List Bool
     definition = foreach image in trainingDataset . robustAround image

The elements of a list of properties must be known when the specification is compiled for
the verification backend, so the length of the list cannot depend on the output of a network.
