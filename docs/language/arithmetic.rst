Arithmetic
==========

.. contents::
   :depth: 1
   :local:

Naturals
--------

The most basic type of number in Vehicle are the natural numbers.
The type of natural numbers is written as ``Nat``.

The available operations over naturals are:

.. list-table::
   :widths: 18 14 35 33
   :header-rows: 1

   * - Operation
     - Syntax
     - Type
     - Support
   * - Add
     - :code:`x + y`
     - :code:`Nat → Nat → Nat`
     - |backendall_full|
   * - Multiply
     - :code:`x * y`
     - :code:`Nat → Nat → Nat`
     - |backendall_full|
   * - Compare
     - | ``x < y``
       | ``x > y``
       | ``x <= y``
       | ``x >= y``
       | ``x == y``
       | ``x != y``
     - ``Nat → Nat → Bool``
     - |backendall_full|

Subtraction and division are not available for naturals, as their results
are not always natural numbers.

Note that inequalities can be chained, so that ``x < y <= z`` will be
expanded to ``x < y and y <= z``.

Reals
-----

The type of real numbers is written as ``Real``.

The available operations over reals are:

.. list-table::
   :widths: 18 14 35 33
   :header-rows: 1

   * - Operation
     - Syntax
     - Type
     - Support
   * - Negation
     - :code:`- y`
     - :code:`Real → Real`
     - |backendall_full|
   * - Add
     - :code:`x + y`
     - :code:`Real → Real → Real`
     - |backendall_full|
   * - Subtract
     - :code:`x - y`
     - :code:`Real → Real → Real`
     - |backendall_full|
   * - Multiply
     - :code:`x * y`
     - :code:`Real → Real → Real`
     - | |backendloss_full|
       | |backendverification_part| (:ref:`⤴ <verifying-linearity-limitations>`)
       | |backendagda_full|
       | |backendrocq_full|
       | |backendimandra_full|
       | |backendisabelle_full|
   * - Divide
     - :code:`x / y`
     - :code:`Real → Real → Real`
     - | |backendloss_full|
       | |backendverification_part| (:ref:`⤴ <verifying-linearity-limitations>`)
       | |backendagda_full|
       | |backendrocq_full|
       | |backendimandra_full|
       | |backendisabelle_full|
   * - Power
     - :code:`x ^ y`
     - :code:`Real → Real → Real`
     - | |backendloss_full|
       | |backendverification_easy|
       | |backendagda_easy|
       | |backendrocq_easy|
       | |backendimandra_easy|
       | |backendisabelle_easy|
   * - Natural log
     - :code:`log x`
     - :code:`Real → Real`
     - | |backendloss_full|
       | |backendverification_easy|
       | |backendagda_easy|
       | |backendrocq_easy|
       | |backendimandra_easy|
       | |backendisabelle_easy|
   * - Exponential
     - :code:`exp x`
     - :code:`Real → Real`
     - | |backendloss_full|
       | |backendverification_easy|
       | |backendagda_easy|
       | |backendrocq_easy|
       | |backendimandra_easy|
       | |backendisabelle_easy|
   * - Compare
     - | ``x < y``
       | ``x > y``
       | ``x <= y``
       | ``x >= y``
       | ``x == y``
       | ``x != y``
     - ``Real → Real → Bool``
     - |backendall_full|
   * - Min
     - :code:`min x y`
     - :code:`Real → Real → Real`
     - |backendall_full|
   * - Max
     - :code:`max x y`
     - :code:`Real → Real → Real`
     - |backendall_full|
   * - Infinity
     - :code:`infinity`
     - :code:`Real`
     - | |backendloss_full|
       | |backendverification_easy|
       | |backendagda_easy|
       | |backendrocq_easy|
       | |backendimandra_easy|
       | |backendisabelle_easy|


.. note::

   We are aware that the disconnect between the semantics of real numbers
   and floating point can lead to soundness bugs in verification. Adding floating
   point types with configurable precision is on our road map.
