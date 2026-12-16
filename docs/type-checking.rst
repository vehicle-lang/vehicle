Type-checking a specification
=============================

Type-checking determines whether a specification is well-formed mathematically,
independently of the actual networks, datasets and parameters it will be used with.

The standard type system includes checks that:

- operations are applied to the right types of data
  (e.g. we do not add a ``Vector`` to a ``Bool``).
- variables are used consistently
  (e.g. the same variable ``x`` isn't used as an ``Nat`` in one place and
  as a ``Tensor`` in another).
- there are no out-of-bounds errors when indexing into ``Vector`` and
  ``Tensor``
  (e.g. if ``xs`` is a vector of size 2 then we don't index into it
  at any position other than ``0`` and ``1``).

Note that most other Vehicle commands will type-check the specification with the
standard type-system automatically as part of their operation.

While 99% of the time the standard type system is what you want, Vehicle also uses
several secondary type systems as part of its internal operation, which can be useful
for understanding why a specification is rejected by a particular backend:

- ``Linearity``, which checks whether quantified variables are used linearly
  [CPP23]_.
- ``Polarity``, which checks whether alternating quantifiers are used [CPP23]_.
- ``Decidability``, which checks which booleans are decidable and which are not
  [ICFP26]_.
- ``GradientCarryingTypes``, which checks which parts of the specification carry
  the gradient information needed to convert them to loss functions.

The design of these type systems is described in the following papers:

.. [CPP23] M. L. Daggitt, R. Atkey, W. Kokke, E. Komendantskaya and L. Arnaboldi.
   `Compiling Higher-Order Specifications to SMT Solvers: How to Deal with Rejection Constructively
   <https://doi.org/10.1145/3573105.3575674>`_.
   In *Proceedings of the 12th ACM SIGPLAN International Conference on Certified Programs
   and Proofs (CPP)*, 2023.

.. [ICFP26] M. L. Daggitt, E. Komendantskaya, A. Sirman, A. Bruni, S. Teuber, J. Smart and G. Passmore.
   `Compositional Neural-Cyber-Physical System Verification in the Interactive Theorem Prover
   of Your Choice <https://doi.org/10.1145/3828680>`_.
   *Proceedings of the ACM on Programming Languages (ICFP)*, 2026.

Command-line interface
----------------------

A specification can be type-checked on the command-line using the
:code:`vehicle typecheck` mode.

.. code-block:: bash

  vehicle typecheck \
    --specification my/project/specification.vcl

The table below contains the full list of possible arguments:

.. option:: --specification, -s

    The ``.vcl`` file containing the specification.

.. option:: --typeSystem, -t

    Optional. A secondary type system to check the specification with, in addition
    to the standard one. One of ``Linearity``, ``Polarity``, ``Decidability`` or
    ``GradientCarryingTypes``.

.. option:: --declaration, -e

    Optional. The name of a declaration in the specification to type-check.
    Can be provided multiple times. If not provided then all declarations
    in the specification are type-checked.

Python interface
----------------

A specification can be type-checked via the Python interface using the
:code:`vehicle_lang.common.typecheck` function:

.. autofunction:: vehicle_lang.common.typecheck

The compiler-facing modules are grouped under ``vehicle_lang.compiler``,
including ``vehicle_lang.compiler.typecheck``.
