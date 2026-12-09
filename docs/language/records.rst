Records
=======

.. contents::
   :depth: 1
   :local:

Basics
------

|backendall_full|

Records allow you to group logical sets of parameters to together.
The syntax for defining a record is as follows:

.. code-block:: agda

    record <name> where
      { <fieldName> : <fieldType>
      , ...
      , <fieldName> : <fieldType>
      }

For example, a record that defines a simple pair can be defined :

.. code-block:: agda

    record Pair where
      { a : Real
      , b : Real
      }

A new instance of this record can be defined by providing a value for each of the record fields as follows:

.. code-block:: agda

    myPair : Pair
    myPair = { a = 1.0, b = 0.5 }

The fields can then be accessed via standard ``.`` notation, e.g.:

.. code-block:: agda

    sumOf : Pair -> Real
    sumOf pair = pair.a + pair.b

Comparisons
-----------

| |backendloss_full|
| |backendverification_full|
| |backendagda_full|
| |backendrocq_full|
| |backendimandra_easy|
| |backendisabelle_easy|

Two records of the same type can be compared using the comparison operators
``==``, ``!=``, ``<=``, ``<``, ``>=`` and ``>``, as long as the types of all the
fields can also be compared.
The comparison is performed field by field, e.g.

.. code-block:: agda

    lowerBound : Pair
    lowerBound = { a = 0.0, b = 0.0 }

    isNonNegative : Pair -> Bool
    isNonNegative pair = lowerBound <= pair

is equivalent to:

.. code-block:: agda

    isNonNegative : Pair -> Bool
    isNonNegative pair = lowerBound.a <= pair.a and lowerBound.b <= pair.b

A comparison between two records holds if it holds for *every* field, with the
exception of ``!=`` which holds if it holds for *any* field.
Comparisons between records can also be chained in the same way as comparisons
between numbers, e.g. ``lowerBound <= pair <= upperBound``.

Arithmetic
----------

| |backendloss_full|
| |backendverification_full|
| |backendagda_full|
| |backendrocq_full|
| |backendimandra_easy|
| |backendisabelle_easy|

By default, arithmetic operations cannot be used on records as they may not always make sense.
However, they can be enabled by adding a ``supports`` clause to the
end of the record declaration, e.g.

.. code-block:: agda

    record Pair where
      { a : Real
      , b : Real
      } supports Addition, Multiplication

The operations enabled by each option are as follows:

.. list-table::
   :widths: 30 70
   :header-rows: 1

   * - Option
     - Operations
   * - :code:`Addition`
     - :code:`x + y`, :code:`x - y`
   * - :code:`Multiplication`
     - :code:`x * y`, :code:`x / y`

As with comparisons, the operations are performed field by field, e.g.

.. code-block:: agda

    doubled : Pair
    doubled = myPair + myPair

results in ``doubled`` being equal to ``{ a = 2.0, b = 1.0 }``.
The types of all the fields must also support the operations.

.. _tensor-records:

Tensors as records
------------------

|backendall_full|

Neural networks usually take and return tensors, but often each index of
such a tensor has its own individual meaning.
For example, a network might take a tensor of type ``Tensor Real [3]`` whose
entries are a temperature, a pressure and a humidity.
Referring to these values as ``x ! 0``, ``x ! 1`` and ``x ! 2`` makes
specifications hard to read and easy to get wrong.

Such tensors are better represented as records, with one field for each index.
This can be achieved by declaring a record and annotating it with ``@tensor``, e.g.

.. code-block:: agda

    @tensor
    record Measurements where
      { temperature : Real
      , pressure    : Real
      , humidity    : Real
      }

Values of type ``Measurements`` are then represented by a tensor of type
``Tensor Real [3]``, where the entries of the tensor are the values of the fields
**in the order in which the fields are declared**.
For example, the record ``{ temperature = 20.0, pressure = 1.0, humidity = 0.6 }``
is represented by the tensor ``[20.0, 1.0, 0.6]``.

Inside the specification, these records can be created and their fields
accessed in exactly the same way as any other record, e.g. ``x.humidity``
rather than ``x ! 2``.
As Vehicle knows the meaning of each field, it can also provide better support,
e.g. error messages, counter-examples and witnesses refer to the fields by name.
However, when compiling the specification to the loss and verification backends,
Vehicle compiles the records away into their underlying tensors, so that using
records in this way has no cost in efficiency.
This representation is used whenever the record is used as the input or output
of a network, as an element of a dataset or as the type of a quantified variable,
as explained in the corresponding sections of the documentation.

The fields of a tensor record may themselves be tensors, in which case the record
is represented by a tensor with one more dimension than its fields.
For example, an image with separate colour channels can be described as follows:

.. code-block:: agda

    @tensor
    record Image where
      { red   : Tensor Real [28, 28]
      , green : Tensor Real [28, 28]
      , blue  : Tensor Real [28, 28]
      }

and is represented by a tensor of type ``Tensor Real [3, 28, 28]``.

As a record annotated with ``@tensor`` must be able to be represented by a tensor,
it must satisfy the following conditions:

#. it must have at least one field.
#. all of its fields must have the same type, and that type must be a tensor.
   Recall that the types ``Real`` and ``Tensor Real []`` are interchangable, and
   therefore fields of type ``Real`` are allowed.

Records annotated with ``@tensor`` can also be compared and support arithmetic
in the same way as any other record.
