Tensors
=======

.. contents::
   :depth: 1
   :local:

Basics
------

Tensors are the basic abstraction underlying most neural network libraries.
If the ``Vector`` type can be thought of as representing a fixed-length
array, then the ``Tensor`` type can be thought of as a multi-dimensional array.

Tensor types are written as ``Tensor A ds`` where ``A`` is the type
of data stored within the tensor and ``ds`` is a list of natural numbers
that represent its dimensions. For example ``Tensor Real [24, 24]`` would be
a 24-by-24 matrix of real numbers.

Note that a 0-dimensional tensor is equivalent to the raw value in Vehicle,
e.g. the type ``Tensor Real []`` can be used interchangeably with ``Real``.

Creation
--------

As tensors are really just vectors underneath the hood, they can be
created by the same three mechanisms as vectors, as well as a fourth one
specific to tensors:

#. Use the same syntax as lists, e.g. the 2-by-2 identity matrix can
   be defined as follows:

   .. code-block:: agda

     identity : Tensor Real [2, 2]
     identity = [ [1, 0], [0, 1] ]

   As with the ``Vector`` type, the type-checker will ensure that all tensors are of the correct size.
   For example, the following would result in an error:

   .. code-block:: agda

     identity : Tensor Real [2, 2]
     identity = [ [1, 0, 1] , [0, 1, 1] ]

   as the second dimension is ``2`` but three elements have been provided.

#. The ``foreach`` syntax:

   .. code-block:: agda

     identity : Tensor Real [1000,1000]
     identity = foreach i j . if i == j then 1 else 0

#. Loading them as a ``dataset``, e.g.

   .. code-block:: agda

     dataset myLargeTensor:
       type = Tensor Real [10000, 10000]

   See the section on datasets for more details.

#. The ``const`` function, which creates a tensor with the given dimensions
   in which every element has the same value, e.g.

   .. code-block:: agda

     zeros : Tensor Real [28, 28]
     zeros = const 0 [28, 28]

   This is particularly useful in combination with the pointwise operations
   below, e.g. ``max (const 0 dims) x`` replaces every negative element of
   ``x`` with ``0``.

Operations
----------

The following operations over tensors are currently supported:

.. list-table::
   :widths: 11 22 34 33
   :header-rows: 1

   * - Operation
     - Syntax
     - Type
     - Support
   * - Lookup
     - ``e ! i``
     - | ``Tensor A [d, ds] →``
       | ``Index d →``
       | ``Tensor A ds``
     - |backendall_full|
   * - Foreach
     - ``foreach i . e``
     - | ``(Index d → Tensor A ds) →``
       | ``Tensor A [d, ds]``
     - |backendall_full|
   * - Comparisons
     - | ``x < y``
       | ``x > y``
       | ``x <= y``
       | ``x >= y``
       | ``x == y``
       | ``x != y``
     - | ``Tensor A ds →``
       | ``Tensor A ds →``
       | ``Bool``
       | (if ``A`` supports comparisons)
     - |backendall_full|
   * - | Pointwise
       | comparisons
     - | ``x <. y``
       | ``x >. y``
       | ``x <=. y``
       | ``x >=. y``
       | ``x ==. y``
       | ``x !=. y``
     - | ``Tensor A ds →``
       | ``Tensor A ds →``
       | ``Tensor Bool ds``
       | (if ``A`` supports comparisons)
     - |backendall_full|
   * - | Pointwise
       | and
     - ``t1 and t2``
     - | ``Tensor Bool ds →``
       | ``Tensor Bool ds →``
       | ``Tensor Bool ds``
     - |backendall_full|
   * - | Pointwise
       | or
     - ``t1 or t2``
     - | ``Tensor Bool ds →``
       | ``Tensor Bool ds →``
       | ``Tensor Bool ds``
     - |backendall_full|
   * - | Reduce
       | and
     - ``reduceAnd t``
     - | ``Tensor Bool ds →``
       | ``Bool``
     - |backendall_full|
   * - | Reduce
       | or
     - ``reduceOr t``
     - | ``Tensor Bool ds →``
       | ``Bool``
     - |backendall_full|
   * - | Pointwise
       | add
     - ``t1 + t2``
     - | ``Tensor A ds →``
       | ``Tensor A ds →``
       | ``Tensor A ds``
       | (if ``A`` supports ``+``)
     - |backendall_full|
   * - | Pointwise
       | subtract
     - ``t1 - t2``
     - | ``Tensor A ds →``
       | ``Tensor A ds →``
       | ``Tensor A ds``
       | (if ``A`` supports ``-``)
     - |backendall_full|
   * - | Pointwise
       | multiply
     - ``t1 * t2``
     - | ``Tensor A ds →``
       | ``Tensor A ds →``
       | ``Tensor A ds``
       | (if ``A`` supports ``*``)
     - |backendall_full|
   * - | Pointwise
       | divide
     - ``t1 / t2``
     - | ``Tensor A ds →``
       | ``Tensor A ds →``
       | ``Tensor A ds``
       | (if ``A`` supports ``/``)
     - |backendall_full|
   * - | Pointwise
       | power
     - :code:`t ^ x`
     - | :code:`Tensor A ds → A → Tensor A ds`
       | (if ``A`` supports ``^``)
     - | |backendloss_full|
       | |backendverification_easy|
       | |backendagda_easy|
       | |backendrocq_easy|
       | |backendimandra_easy|
       | |backendisabelle_easy|
   * - | Pointwise
       | natural log
     - :code:`log t`
     - | :code:`Tensor A ds → Tensor A ds`
       | (if ``A`` supports ``log``)
     - | |backendloss_full|
       | |backendverification_easy|
       | |backendagda_easy|
       | |backendrocq_easy|
       | |backendimandra_easy|
       | |backendisabelle_easy|
   * - | Pointwise
       | exponential
     - :code:`exp t`
     - | :code:`Tensor A ds → Tensor A ds`
       | (if ``A`` supports ``exp``)
     - | |backendloss_full|
       | |backendverification_easy|
       | |backendagda_easy|
       | |backendrocq_easy|
       | |backendimandra_easy|
       | |backendisabelle_easy|
   * - | Reduce
       | add
     - ``reduceAdd t``
     - | ``Tensor A ds → A``
       | (if ``A`` supports ``+``)
     - |backendall_full|
   * - | Reduce
       | multiply
     - ``reduceMul t``
     - | ``Tensor A ds → A``
       | (if ``A`` supports ``*``)
     - |backendall_full|
   * - | Pointwise
       | min
     - ``min t1 t2``
     - | ``Tensor A ds →``
       | ``Tensor A ds →``
       | ``Tensor A ds``
       | (if ``A`` supports ``min``)
     - |backendall_full|
   * - | Pointwise
       | max
     - ``max t1 t2``
     - | ``Tensor A ds →``
       | ``Tensor A ds →``
       | ``Tensor A ds``
       | (if ``A`` supports ``max``)
     - |backendall_full|
   * - | Reduce
       | min
     - ``reduceMin t``
     - | ``Tensor A ds → A``
       | (if ``A`` supports ``min``)
     - |backendall_full|
   * - | Reduce
       | max
     - ``reduceMax t``
     - | ``Tensor A ds → A``
       | (if ``A`` supports ``max``)
     - |backendall_full|
   * - Transpose
     - ``transpose t``
     - | ``Tensor A ds →``
       | ``Tensor A (reverse ds)``
     - | |backendloss_full|
       | |backendverification_full|
       | |backendagda_easy|
       | |backendrocq_part| (:ref:`⤴ <exporting-rocq-transpose-limitation>`)
       | |backendimandra_full|
       | |backendisabelle_full|
   * - Constant
     - ``const x ds``
     - | ``A → (ds : List Nat) →``
       | ``Tensor A ds``
     - |backendall_full|

Non-constant dimensions
-----------------------

As with vectors, although the dimensions of a tensor are usually a
list of constants (e.g. ``[1, 2, 3]``), in practice they can be any
valid expression of type ``List Nat``.
For example:

- ``Tensor Real [2 + d]`` is the type of one-dimensional tensors of length ``2 + d``.

- ``Tensor Real (10 :: ds)`` is the type of tensors whose first dimension
  is of size 10 and then has remaining dimensions ``ds``.
