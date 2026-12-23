Exporting a specification to an ITP
===================================

The end goal for most Vehicle projects is to verify that the neural network
obeys the specification. However, in some projects it is also desirable to use
the specification to prove that some larger development that *uses* the neural
network is also functionally correct.

Take the car example in the list of example Vehicle projects. Here the end
goal is to prove that the car being steered by the neural network never leaves
the road. This safety property is not just a property of the neural network, but
is instead a temporal property about the model of the entire system, e.g. the car,
the road, the physics of the system. The problem is that Vehicle is not designed
for modelling or reasoning about anything except neural networks.

To get around this, Vehicle is capable of exporting a verified specification to
*Interactive Theorem Provers* (ITPs), which are much more general purpose systems
that are capable of formalising and reasoning about arbitrary code and models.

This can be done using the :code:`vehicle export` command.
The usual workflow is to first verify the specification, saving the results in a
verification cache (see :doc:`verifying`), and then to export the specification
from that cache:

.. code-block:: bash

  vehicle export \
    --target Agda \
    --cache examples/windController/windController.vcl-cache \
    --output examples/windController/agdaProof/WindControllerSpec.agda

When exporting from a cache, the specification, networks, datasets and parameters
are all read from the cache, and so do not need to be provided again.

Alternatively, a specification can be exported before it has been verified by
providing it directly, e.g.

.. code-block:: bash

  vehicle export \
    --target Agda \
    --specification examples/windController/windController.vcl \
    --output examples/windController/agdaProof/WindControllerSpec.agda

In this case the properties in the specification are exported as assumptions
(e.g. postulates in Agda and axioms in Rocq) rather than proven facts.

Exporting from Python
---------------------

To export a specification from its verification cache from Python, as ``vehicle export --cache`` does, use ``vehicle_lang.exporting.export``, given the cache opened with ``vehicle_lang.verification.VerificationCache.open``. To export a specification that has not been verified, as ``vehicle export --specification`` does, use ``vehicle_lang.exporting.export_as_assumptions``. To check a verification cache as part of a script, use ``vehicle_lang.validation.validate``.

.. autoclass:: vehicle_lang.exporting.ITP
     :members:

.. autofunction:: vehicle_lang.exporting.export

.. autofunction:: vehicle_lang.exporting.export_as_assumptions

Command-line options
--------------------

The full list of command line arguments available for the :code:`export` command
is as follows. Exactly one of ``--cache`` and ``--specification`` must be provided.

.. option:: --target, -t

    Set which ITP to export the specification to.
    Options are :code:`Agda`, :code:`Rocq` and :code:`Isabelle`.

.. option:: --cache, -c

    The location of the verification cache from which the
    exported specification should be generated.

.. option:: --specification, -s

    The ``.vcl`` file containing the specification to export. The properties in the
    specification are exported as assumptions rather than proven facts.

.. option:: --declaration, -e

    Optional, and only with ``--specification``. The name of a declaration in the
    specification to export. Can be provided multiple times. If not provided then
    all declarations are exported.

.. option:: --network, -n

    Optional, and only with ``--specification``. See the description in :doc:`verifying`.

.. option:: --dataset, -d

    Optional, and only with ``--specification``. See the description in :doc:`verifying`.

.. option:: --parameter, -p

    Optional, and only with ``--specification``. See the description in :doc:`verifying`.

.. option:: --output, -o

    Set the name and location of the generated output file.
    If not provided then the output is printed to the command line.

.. option:: --module-name, -m

    Set the full name of the generated module, e.g. ``--module-name Foo.Bar.Baz``.
    This is useful when the generated file is placed inside a larger project.
    If not provided then the name of the output file (without its extension) is used.
    This currently only affects the Agda backend.

.. option:: --constructive-reals, -r

    Rocq only. Use constructive reals instead of the mathcomp reals.

Supported backends
------------------

Currently the Agda, Rocq and Isabelle interactive theorem provers are supported, but adding
support for new ones should be relatively simple, assuming that they have
the ability to call out to external solvers. Please get in touch if you are
interested in adding support for a new ITP.

Agda
~~~~

The Agda backend generates a new Agda module with the functions in the
specification lifted to the Agda type :code:`Set`. The proofs of the
properties are provided by a macro called :code:`checkSpecification`.
This macro calls ``vehicle validate`` on the verification cache, which
then checks the status of the specification. Consequently no
expensive reverification occurs when you try to type-check the Agda
module.

The generated Agda module provides a full interface which can then be
used to build and prove properties about a model of the larger system.
See the car example project for a demonstration of this.

Limitations
***********

Postulated resources
####################

When exporting a specification, the parameters are inserted into the
Agda version of the specification but at the moment the networks and
datasets are left as postulates. This allows them to be used and
programmed with abstractly but not to be evaluated or inspected.

This is not a fundamental limitation, as it would be possible to
gain the ability to evaluate them by implementing an Agda tactic
that marshalled the arguments, and then unmarshalled the results. This would
however be a significant undertaking.

Poor interaction with Agda's caching mechanism
##############################################

Due to its caching machinery, currently Agda only calls the
:code:`checkSpecification` macro when first type-checking the
generated module or its contents changes. This means that it won't
automatically detect changes to the backing network within a single
Agda session. See `issue #73 <https://github.com/vehicle-lang/vehicle/issues/73>`_
for an upstream link to the proposed fix on Agda's end to guarantee
the macro gets called every time the generated module is type-checked.

Rocq
~~~~

The Rocq backend produces a new specification with the specification's functions
lifted to Rocq's :code:`Prop` type. Network properties are emitted as opaque
:code:`Axiom` declarations by default, or — when :code:`--cache` is supplied —
as :code:`Lemma` declarations discharged at proof-checking time by the
:code:`vehicle_validate` tactic from the :code:`vehicle-rocq` companion
library, which invokes :code:`vehicle validate --cache=...` and trusts the
cached solver result if the recorded file hashes still match.

The generated spec is closely linked to the popular mathcomp libraries,
this allows for a more capable and expressive language for wider proofs.
See the car example project for a demonstration of its usage.

Limitations
***********

Postulated resources
####################

Similarly to Agda, networks and datasets are expressed as opaque :code:`Parameter`
declarations within Rocq. Hence it is not possible to evaluate a network within Rocq.

.. _exporting-rocq-transpose-limitation:

Rank of ``transpose``
#####################

Targeting Rocq with a ``transpose`` of rank higher than 2 is a compile-time
error. The mathcomp matrix module wrapped by ``'nT[R]_(us)`` does not
expose the tabulate-and-lookup primitive that the general-rank case would
need.

Isabelle
~~~~~~~~

The Isabelle backend produces a new specification in Isabelle.
Properties proven by Vehicle are expressed as Isabelle Locales:
Neural Networks are fixed parameters of the locale and proven properties
are assumptions of the locale.
We generate the spec using the AFP's tensor formalization in `Deep_Learning`.
Dependent tensor and index types are represented using Isabelle's `typedef` mechanism.

Limitations
***********

Network Evaluation
##################

Neural networks are represented as fixed parameters of the locale and cannot be evaluated
within Isabelle.

No integration with verification cache
######################################
There is currently no integration with Vehicle's verification cache,
meaning that it is up to the user to guarantee that the compiled specification
does not become out of date with the Vehicle spec.
