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

The type of a property must be ``Bool``, ``Vector Bool n`` or ``Tensor Bool dims``.
It can be omitted if Vehicle can infer it from the definition. In the latter two cases, Vehicle will report the status of each
element of the ``Vector`` or ``Tensor`` individually.

Multiple properties
-------------------

|backendall_full|

Vehicle also supports properties that are vectors or tensors of Booleans.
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
