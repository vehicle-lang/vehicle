Quantifiers
===========

.. contents::
   :depth: 1
   :local:

Quantifying over infinite sets
------------------------------

| |backendloss_full|
| |backendverification_part| (:ref:`⤴ <verifying-quantifier-limitations>`)
| |backendagda_full|
| |backendrocq_full|
| |backendimandra_full|
| |backendisabelle_full|

One of the main advantages of Vehicle compared to a testing framework is
that it can be used to state and prove specifications that describe the
network's behaviour over an infinite set of values.

Suppose you have the following network which produces two outputs:

.. code-block:: agda

   network f:
     input x:
       type = Tensor Real [10, 10]
     output y:
       type = Tensor Real [2]

and would like to specify that *for any input the network's first
output is always positive*.
This can be achieved by using the ``forall`` quantifier as follows:

.. code-block:: agda

   forall x . f x ! 0 > 0

which brings a new variable ``x`` of type ``Tensor Real [10, 10]`` into
scope. The variable ``x`` has no assigned value and therefore represents
an arbitrary input.

Similarly, if trying to specify that *there exists at least one input for which
the network's first output is positive*, the ``exists`` quantifier can be
used as follows:

.. code-block:: agda

   exists x . f x ! 0 > 0

As with lambda functions, the quantified variables can be annotated with
their types:

.. code-block:: agda

   exists (x : Tensor Real [10, 10]) . f x ! 0 > 0

and multiple variables can be quantified over at once:

.. code-block:: agda

   exists x i . f x ! i > 0

In many cases you don't want the property to hold over *all* the
values in the set, but only a (still infinite) subset of them.
For example, network inputs are frequently normalised to lie
within the range ``[0, 1]``. If the quantified variable's domain is not
also restricted to this range, then Vehicle will produce spurious
counter-examples to the specification.

In general such restrictions can be achieved by combining a quantifier
with an implication as follows:

.. code-block:: agda

   forall x. (forall i j . 0 <= x ! i ! j <= 1) => f x ! 0 > 0

Quantifying over finite sets
----------------------------

|backendall_full|

While most specifications will quantify over at least one variable
with an infinite domain, sometimes one might also want to quantify
over a finite set of values. There are multiple ways of doing this:

Quantifying over an ``Index``
+++++++++++++++++++++++++++++

The first approach is to quantify over a variable with the ``Index``
type. For example:

.. code-block:: agda

   pointwiseLess : Vector Real 3 -> Vector Real 3 -> Bool
   pointwiseLess x y = forall (i : Index 3) . x ! i < y ! i

is semantically equivalent to:

.. code-block:: agda

   pointwiseLess : Vector Real 3 -> Vector Real 3 -> Bool
   pointwiseLess x y = x ! 0 < y ! 0 and x ! 1 < y ! 1 and x ! 2 < y ! 2

The type annotation ``Index 3`` on the quantified variable ``i`` is
included for clarity but is not needed in practice as it can be inferred
by the compiler.

Quantifying over a collection
+++++++++++++++++++++++++++++

Alternatively quantifiers can be modified with the ``in`` keyword to
quantify over all the values contained within a ``List``, ``Vector`` or ``Tensor``:

.. code-block:: agda

   myList : List Real
   myList = [0.4, 1.1, 0.2]

   myListInRange : Bool
   myListInRange = forall x in myList . 0 <= f x <= 1

During compilation Vehicle will automatically expand this out
to a sequence of conjunctions as follows:

.. code-block:: agda

   myListInRange : Bool
   myListInRange = 0 <= f 0.4 <= 1 and 0 <= f 1.1 <= 1 and 0 <= f 0.2 <= 1

Quantifying over records
------------------------

| |backendloss_full|
| |backendverification_part| (:ref:`⤴ <verifying-quantifier-limitations>`)
| |backendagda_full|
| |backendrocq_full|
| |backendimandra_full|
| |backendisabelle_full|

Quantified variables may also have a record type, as long as every field of the
record can itself be quantified over, i.e. every field is either a ``Real``, a
tensor of ``Real`` values, an ``Index`` or another record that can be quantified over.
For example, given the following records:

.. code-block:: agda

   record Point:
     x : Real
     y : Real

   record LabelledPoint:
     point : Point
     label : Index 3

the property *for any point in the unit square, the network's score for the
point's label is positive* can be written as follows:

.. code-block:: agda

   network f:
     input x:
       type = Tensor Real [2]
     output y:
       type = Tensor Real [3]

   inUnitSquare : Point -> Bool
   inUnitSquare p = 0 <= p.x <= 1 and 0 <= p.y <= 1

   property positive:
     type = Bool
     definition = forall (w : LabelledPoint) .
       inUnitSquare w.point => f [w.point.x, w.point.y] ! w.label > 0

Quantifying over a record is equivalent to quantifying over each of its fields
separately, and so the above property is equivalent to:

.. code-block:: agda

   positive : Bool
   positive = forall (wx : Real) (wy : Real) (wl : Index 3) .
     0 <= wx <= 1 and 0 <= wy <= 1 => f [wx, wy] ! wl > 0

When Vehicle needs to refer to the variables for the individual fields, e.g. when
reporting a counter-example or an error, it names them after the path to the
field in the record, e.g. ``w.point.x``, ``w.point.y`` and ``w.label``.

Quantifying over tensor records
+++++++++++++++++++++++++++++++

A :ref:`tensor record <tensor-records>` is quantified over as a single tensor, rather than one field at a time.
As records can be compared (see :doc:`records <records>`), the domain of such a
variable can conveniently be restricted using bounds that are themselves
records, e.g.

.. code-block:: agda

   tensor record Pair:
     a : Real
     b : Real

   lowerBound : Pair
   lowerBound = { a = 0, b = 0 }

   upperBound : Pair
   upperBound = { a = 10, b = 10 }

   network f:
     input x:
       type = Pair
     output y:
       type = Pair

   property increasing:
     type = Bool
     definition = forall x . lowerBound <= x <= upperBound => (f x).a > x.a

Any counter-examples or witnesses found for ``x`` are displayed as records.
