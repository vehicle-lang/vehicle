Differentiable Logics
=====================

|backendall_full|

.. contents::
   :depth: 1
   :local:

Basics
------

Vehicle's loss function backend allows you to translate logical specifications into
differentiable loss functions that can be used to train neural networks.
This is achieved by using a *Differentiable Logic* which maps the Boolean operations such as ``and``, ``or``, ``not`` in the specification to real-valued operations.

Vehicle comes with three built-in differentiable logics:

* ``VehicleLoss``.
* ``DL2Loss``, which is based on the logic from the
  `DL2 <https://proceedings.mlr.press/v97/fischer19a.html>`_ paper.
* ``QLLAdditive``, from the `Adequate Losses via Quantitative Linear Logic <https://arxiv.org/abs/2605.13348>`_ paper,
  whose conjunction and disjunction are smooth approximations
  of ``max`` and ``min``. Its sharpness is controlled by the parameter
  ``qllTemperature``: the larger its value, the closer the approximation.
  As with any other parameter, its value can either be fixed when the
  specification is loaded, e.g. with
  ``vehicle_lang.common.QLLAdditiveDifferentiableLogic(qllTemperature=1)``, or passed
  to the loss functions when they are called, e.g.
  ``loss_fn(qllTemperature=1, ...)``, which allows it to change during training
  (see :ref:`parameters <loss-parameters>`). It only needs to be provided when
  ``QLLAdditive`` is the selected logic.

Every differentiable logic is a value of the following record type:

.. code-block:: agda

  record DifferentiableTensorLogic where
    { trueElement               : Real
    , falseElement              : Real
    , pointwiseNegation         : Tensor Real dims -> Tensor Real dims
    , pointwiseConjunction      : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
    , pointwiseDisjunction      : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
    , pointwiseLessThan         : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
    , pointwiseLessEqualThan    : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
    , pointwiseGreaterThan      : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
    , pointwiseGreaterEqualThan : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
    , pointwiseEqual            : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
    , pointwiseNotEqual         : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
    , reduceConjunction         : Tensor Real dims -> Real
    , reduceDisjunction         : Tensor Real dims -> Real
    }

The ``trueElement`` and ``falseElement`` fields are the values that ``True``
and ``False`` are translated to. The ``pointwise`` fields translate the
corresponding Boolean operations applied element by element to tensors,
and the ``reduce`` fields translate the conjunction and disjunction of all
the elements of a tensor.

Custom logics
-------------

You can also define your own differentiable logic by declaring a value of
type ``DifferentiableTensorLogic`` in your specification, e.g.

.. code-block:: agda

  CustomDL : DifferentiableTensorLogic
  CustomDL =
    { trueElement                = 0
    , falseElement               = infinity
    , pointwiseNegation          = \{dims} x -> (const 1 dims) / x
    , pointwiseConjunction       = \x y -> x + y
    , pointwiseDisjunction       = \x y -> x * y
    , pointwiseLessThan          = \{dims} x y -> max (const 0 dims) (x - y)
    , pointwiseLessEqualThan     = \{dims} x y -> max (const 0 dims) (x - y)
    , pointwiseGreaterThan       = \{dims} x y -> max (const 0 dims) (y - x)
    , pointwiseGreaterEqualThan  = \{dims} x y -> max (const 0 dims) (y - x)
    , pointwiseEqual             = \{dims} x y -> max (const 0 dims) (x - y) + max (const 0 dims) (y - x)
    , pointwiseNotEqual          = \{dims} x y -> (const 1 dims) / (max (const 0 dims) (x - y) + max (const 0 dims) (y - x))
    , reduceConjunction          = \xs -> reduceAdd xs
    , reduceDisjunction          = \xs -> reduceMul xs
    }

In this logic, ``0`` means that a constraint is satisfied and larger values mean that
it is further from being satisfied. Note that strict and non-strict inequalities are
treated the same in this logic, but you could define them differently if desired.

To use a custom logic, pass the name of its declaration wherever a logic is expected,
e.g. ``vehicle compile train --logic CustomDL ...`` on the command line, or
``logic=vehicle_lang.common.CustomDifferentiableLogic("CustomDL")`` in Python
(see :doc:`../training`).
