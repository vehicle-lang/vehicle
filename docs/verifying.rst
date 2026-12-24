Verifying a specification
=========================

Given a suitable specification, Vehicle can be used to check whether a particular
neural network satisfies it.

To do this, Vehicle relies on a type of tool called a *neural network solver*.
As input, such tools take in a *query*, a set
of equality and inquality constraints relating the inputs and outputs of the neural network.
They then attempt to find to an assignment to the inputs that satisfy all the constraints
at the same time.
They can therefore be thought of as domain-specific SMT solvers.

However, these queries are written in a very low-level format and are often
extremely large. Furthermore they often don't support operations such as disjunction.
Consequently they are very difficult to write or read, and a single high-level
property often needs to be split up into many queries in a non-obvious manner.

However, Vehicle is capable of generating queries automatically from a specification
and verifying them using neural network solvers.
Using the satisfiability results from the solvers, Vehicle can then reconstruct the
truth status for the high-level original properties as well as witnesses and counter-examples.

Vehicle does not come with a solver, so you will need to install one separately.
Any solver that implements the `VNN-LIB 2.0 <https://www.vnnlib.org/>`_ solver interface
is supported, as well as `Marabou <https://github.com/NeuralNetworkVerification/Marabou>`_.

Simple verification
-------------------

The simplest way to verify a specification is to get Vehicle to both generate
the queries and perform the verification in a single step.
This may be performed using the ``verify`` mode and passing a ``.vcl`` file as
the value of the ``specification`` argument.

.. code-block:: bash

  vehicle verify \
    --specification my/project/mnist-robustness.vcl \
    --network classify:my/project/mnist.onnx \
    --dataset trainingImages:my/project/mnist-trainingImages.idx \
    --dataset trainingLabels:my/project/mnist-trainingLabels.idx \
    --parameter epsilon:0.1 \
    --solver Marabou \
    --solver-args "--seed=1"

The table below contains the full list of command line arguments available
for the ``verify`` command when ``specification`` is a ``.vcl`` file.

.. option:: --specification, -s

    The ``.vcl`` file containing the specification to compile.

.. option:: --backend, -b

    The library that the networks belong to, one of ``onnx``, ``pytorch`` or ``tensorflow``.
    Defaults to ``onnx``. PyTorch and TensorFlow networks are converted to ONNX for the solver.
    It is not used when verifying a folder of compiled queries. See :ref:`checking-witnesses`.

.. option:: --network, -n

    Provide the implementation of a network declared in the specification.
    Its value should consist of a colon-separated pair of the name of the network
    in the specification and a file path, i.e.

    .. code-block:: bash

      --network NAME:FILEPATH

    The file must be one that the backend chosen by :option:`--backend` accepts:
    an ONNX file (``.onnx``) for ``onnx``, a PyTorch program saved by
    ``torch.export.save`` (``.pt2``) for ``pytorch``, or a Keras model
    (``.keras`` or ``.h5``) for ``tensorflow``. See :ref:`checking-witnesses`.

    Can be used multiple times if the specification involves more than one network.

.. option:: --dataset, -d

    Provide a dataset declared in the specification.
    Its value should consist of a colon-separated pair of the name of the dataset
    in the specification and a file path, i.e.

    .. code-block:: bash

      --dataset NAME:FILEPATH

    Can be used multiple times if the specification involves more than one dataset.

.. option:: --parameter, -p

    Provide a parameter referenced in the specification.
    Its value should consist of a colon-separated pair of the name of the parameter
    in the specification and its value, i.e.

    .. code-block:: bash

      --parameter NAME:VALUE

    Can be used multiple times to provide multiple parameters.

.. option:: --solver, -v

    Location of the executable for the solver. Alternatively, if only the executable name is provided
    then Vehicle will search for it in the ``PATH`` environment variable.
    Any solver that is compatible with VNN-LIB 2.0 is supported, as well as :code:`Marabou`.

.. option:: --solver-args, -a

    Allows extra arguments to be passed directly to the solver.

.. option:: --timeout

    The maximum time in seconds that the solver may spend on each query.
    If not provided then there is no limit. A property whose query times out
    is reported as unknown.

.. option:: --cache, -c

    The location to write out the verification cache that provides a permanent record
    of the results of the verification. See the sections below for more detail.

.. option:: --select

    A property, element of a property, or query to verify, e.g. ``'robust[3]'``. Can be used multiple times.
    If not provided then everything is verified. See :ref:`selecting`.

.. option:: --no-sat-print

    Prevents Vehicle from printing witnesses and counter-examples found during verification.

.. warning::

    The :code:`verify` command is not atomic.
    Verification involves repeatedly loading the network(s) from disk
    and Vehicle will not detect changes to the networks that occur
    while the command is running.

Verifying from Python
---------------------

Verifying from Python takes two steps. ``vehicle_lang.verification.compile_queries`` compiles the specification to queries in a verification cache, given the ``specification`` path plus the same ``networks``, ``datasets`` and ``parameters`` dictionaries you would use on the CLI, and returns the cache, a ``vehicle_lang.verification.VerificationCache``. ``vehicle_lang.verification.verify`` then verifies the cache:

.. code-block:: python

  from vehicle_lang.backend.onnx import ONNXReferenceBackend
  from vehicle_lang.verification import compile_queries, verify

  cache = compile_queries(
     specification="spec.vcl",
     cache="spec-cache",
     networks={"controller": "controller.onnx"},
     backend=ONNXReferenceBackend(),
  )
  for event in verify(cache, solver="Marabou"):
     print(event)

The same cache can be verified with any of the supported solvers.
A cache that has already been compiled, e.g. by ``vehicle compile queries``, can be opened with ``VerificationCache.open("spec-cache")``, which raises a ``VerificationCacheError`` if the folder has not been compiled for verification.
All keyword arguments map directly to the CLI flags documented above.
``verify`` returns a ``vehicle_lang.common.progress.Run``, which starts verifying when it is iterated over, and yields the progress events as verification proceeds.
It can also be iterated over asynchronously, with ``async for``, without blocking the event loop.
Calling its ``cancel`` method, from any thread, cancels verification and stops the solver, as does ending iteration early, e.g. by leaving a ``with`` block around it, or cancelling the task that is iterating over it.
The events, and the guarantees on their order, are described in ``vehicle_lang.common.progress``, and are also produced by ``search`` (see :doc:`training`).
Problems that prevent compiling or verification from starting, such as a specification that cannot be compiled or a solver that cannot be found, are raised as a ``vehicle_lang.VehicleError``.
A query that the solver fails to decide, for example because it crashes or times out, does not raise an exception: it is reported as a ``QueryError`` event, whose ``failure`` field says what went wrong, and the property is left undecided.

A query that the solver reports it cannot decide is reported as a ``QueryFinish`` event with a ``QueryUndecided`` result, and the remaining queries are still run, as they may decide the property.

The ``backend`` argument of ``compile_queries`` is the backend of the library that the networks belong to.
Each network in ``networks`` may be given either as the path to an ONNX file, whatever the backend, or to a file of that library, as on the command line, or as a network of that library: an ``onnx.ModelProto`` for ``ONNXReferenceBackend``, a PyTorch module for ``PyTorchBackend``, or a Keras model for ``TensorFlowBackend``.

.. code-block:: python

  from vehicle_lang.backend.pytorch import PyTorchBackend

  cache = compile_queries(
     specification="spec.vcl",
     cache="spec-cache",
     backend=PyTorchBackend(),
     networks={"controller": controller},
  )

.. _checking-witnesses:

Checking witnesses
------------------

Every witness or counterexample found by the solver is checked before it is accepted, by evaluating the property at it with the ONNX files of the networks that the cache was compiled with, using the ONNX reference backend.
As the solver is only given ONNX files, PyTorch and TensorFlow networks are first converted to ONNX, and the witnesses are checked with the converted networks.
The converted networks are written to the folder ``.vcl-networks`` in the verification cache, which the cache refers to, so that it can be validated later.
To convert a network, Vehicle needs the shapes of its inputs, and so they must be known from its type in the specification.

A witness that does not satisfy the property is rejected.
This is reported as a ``QueryError`` event whose ``failure`` is a ``WitnessRejected``, which gives the values found by the solver, and the property is left undecided.
A witness may be rejected because of a bug in the solver, a bug in Vehicle, or because the witness lies so close to a boundary in the property that rounding errors decide which side of it the witness lies on.

The result of each property is reported as a ``PropertyFinish`` event, whose ``result`` is ``Verified``, ``Falsified``, or ``Inconclusive`` if the solver could not decide the queries needed to decide it.
Its ``evidence`` lists the quantified sub-properties that decided the property, of which there may be several, e.g. both parts of ``(exists x . ...) and (forall y . ...)`` are needed to show that it is true:

.. code-block:: python

  import vehicle_lang.common.progress as vcl

  for event in result:
     if isinstance(event, vcl.PropertyFinish):
        print(event.property_address, event.verified)
        for evidence in event.result.evidence:
           if isinstance(evidence, (vcl.WitnessFound, vcl.CounterexampleFound)):
              for name, variable in evidence.variables.items():
                 print(name, variable.type_name, variable.value)

The other kinds of evidence are ``NoWitnessExists`` and ``NoCounterexampleExists`` and, for an ``Inconclusive`` result, ``NoWitnessFound`` and ``NoCounterexampleFound``.

For the common case of a property with a single quantifier, ``Verified.witness()`` gives the witness of an ``exists``, and ``Falsified.counterexample()`` the counterexample to a ``forall``:

.. code-block:: python

  # For a property `forall x . ...`.
  if isinstance(event.result, vcl.Falsified):
     counterexample = event.result.counterexample()
     if counterexample is not None:
        for name, variable in counterexample.variables.items():
           print(name, variable.value)

They raise a ``ValueError`` if the property is not a single quantifier of that kind, and return ``None`` if it was decided without needing the solver.
``evidence`` is empty if the property was decided without needing the solver.

.. autofunction:: vehicle_lang.verification.compile_queries

.. autoclass:: vehicle_lang.verification.VerificationCache
    :members: open, folder, read_results

.. autofunction:: vehicle_lang.verification.verify

.. autoclass:: vehicle_lang.common.progress.Run
    :members: cancel, cancelled

.. automodule:: vehicle_lang.common.progress

.. _selecting:

Selecting what to verify
------------------------

By default every property in the specification is verified.
To run only some of them, use the :code:`--select` option, which can be given multiple times, or the ``select`` argument in Python, which is a list.
Each selector is one of:

- ``robust`` - every element of the property ``robust``;
- ``robust[3]`` - the element of ``robust`` at index 3, or every element under it if ``robust`` has more than one dimension;
- ``robust[3,1]`` - a single element of ``robust`` if it has two dimensions;
- ``robust[3]:2`` - query 2 of ``robust[3]``, i.e. that in the file ``robust-3/query2.txt`` of the verification cache.

.. code-block:: bash

  vehicle verify \
    --specification my/project/robustness-cache \
    --solver Marabou \
    --select 'robust[3]' \
    --select 'robust[7]:2'

Many shells treat square brackets specially, so put selectors that contain them in quotes.

In Python, the address in a progress event can also be used as a selector, e.g. to run a query that failed again with a longer timeout:

.. code-block:: python

  failed = [e.query_address for e in verify(cache, solver="Marabou", timeout=10)
            if isinstance(e, vcl.QueryError)]
  for event in verify(cache, solver="Marabou", timeout=600, select=failed):
     print(event)

Queries that are not selected are treated as undecided.
Therefore a single query may show that a ``forall`` is false, by finding a counterexample, but the ``forall`` is only shown to be true if all of its queries are run together.
If a property is left undecided when only some of its queries are selected, then the result recorded for it in the cache by an earlier run is kept.

The results of properties that are not selected are also kept, so a cache can be verified in several runs.
However, compiling the specification clears its results, which happens each time that ``vehicle verify`` is given a ``.vcl`` file, or that ``Specification.verify`` is used.
To verify a specification in several runs, compile it once to a verification cache, and verify the cache.
The whole specification is always compiled, so it is only reported as verified by ``vehicle validate`` once every property has been.

Advanced verification
---------------------

There are several reasons why one might want to check the verification status of
a specification some time after having initially called ``verify``:

  1. The verification could be part of an automated test suite in a continuous
  integration framework.

  1. The specification could have been exported to an interactive theorem prover
  whose workflow consists of regularly rechecking the validity of proofs.

Unfortunately, depending on the size of the network and the complexity of the
specification, verification can be a very expensive procedure taking hours or days.
Therefore, simply calling ``verify`` every time you want to check the status
of a specification may not be desirable.

Vehicle allows you to avoid unnecessary re-verification using the notion of
a *verification cache*.

Structure of a verification cache
+++++++++++++++++++++++++++++++++

A cache can hold the output of compiling a specification for verification, for
search (see :doc:`training`), or for both. Each of the two owns its own files in the
cache, and compiling the specification into the cache for one of them replaces only
its own files, keeping those of the other.

When compiled for verification, the cache contains:

- ``.vcl-cache-index`` - this file stores the critical information for the cache,
  including:

  * the list of properties contained within the cache
  * the file path and hash of any external resources that were used to create the cache. In particular the original specification, the networks and the datasets passed to the compiler.

- ``.vcl-witness-predicates`` - the functions used to check the witnesses and
  counter-examples found by the solver.

When compiled for search, the cache contains ``.vcl-search-index``, which lists the
properties and the specification and logic used, and ``.vcl-search-program``, which
contains the functions that are searched.

Next, for each property named ``<property>`` in the original specification
the cache contains a folder ``<property>``. When compiled for verification, the folder
contains the following files:

- ``query1.txt``, ``query2.txt``, etc. - these files are the
  list of queries that need to passed to the solver to ascertain whether the
  property holds or not.

- ``plan.vcl-plan`` - this file contains all the information necessary
  to reconstruct the status of the property as written in the original
  specification file, from the results of the individual queries.

When compiled for search, it contains ``search.vcl-search``, the structure of the
property that is searched.

After verification, the folder will also contain ``verification.vcl-result``, and
after search ``search.vcl-result``. These files store whether the property was
found to be true (``Verified``), false (``Falsified``), neither (``Inconclusive``), or
could not be decided because of an error (``Errored``). The results of each can be
read with the ``read_results`` method of the ``VerificationCache`` or ``SearchCache``. Only the result of verification
is used by ``vehicle validate``, as search cannot show that a property holds.

The folder of an individual property in a tensor of properties is named after
the property and its indices, e.g. ``robust-0`` for ``robust ! 0``.

Generate a verification cache
+++++++++++++++++++++++++++++

A verification cache can be generated without running a solver by using the
``vehicle compile queries`` command, e.g.

.. code-block:: bash

  vehicle compile queries \
    --format VNNLibQueries \
    --cache my/project/robustness-cache \
    --specification my/project/mnist-robustness.vcl \
    --network classify:my/project/mnist.onnx \
    --dataset trainingImages:my/project/mnist-trainingImages.idx \
    --dataset trainingLabels:my/project/mnist-trainingLabels.idx \
    --parameter epsilon:0.1

The ``--cache`` argument determines where the verification cache will be written to.

The full list of relevant command line options is:

.. option:: --format, -f

    The query format. There are currently two query formats supported:
    ``MarabouQueries`` and ``VNNLibQueries``. Only ``VNNLibQueries`` can be
    verified by ``vehicle verify``, whichever solver is used.

.. option:: --cache, -c

    The folder of the cache in which to store the compiled queries and the
    verification plan. It may already contain the output of compiling the
    specification for search, which is kept.

.. option:: --declaration, -e

    The name of a property in the specification to compile. Can be provided
    multiple times. If not provided then all properties are compiled.

The ``--specification``, ``--network``, ``--dataset`` and ``--parameter`` arguments
are the same as those described in ``verify`` mode above.

Calling the solver
++++++++++++++++++

It is possible to use the ``verify`` command to verify a specification via its
pre-generated verification cache.
Suppose the folder ``my/project/robustness-cache`` was generated by the ``vehicle compile`` command
as described above, then the specification can be verified by using the ``vehicle verify`` command
and passing the folder ``my/project/robustness-cache`` to the ``--specification`` argument instead of
the original ``.vcl`` file, e.g.

.. code-block:: bash

  vehicle verify \
    --specification my/project/robustness-cache \
    --solver Marabou

The queries in the cache must be in the ``VNNLibQueries`` format, whichever solver is used.
For Marabou, each query is translated to Marabou's own format when it is verified, and
the translation is written next to it, e.g. to ``query1.marabou.txt`` for ``query1.txt``.
The results of the verification are written back into the cache.

The full list of available command line arguments are as follows:

.. option:: --specification, -s

    The location of the verification cache previously generated by Vehicle.

.. option:: --solver, -v

    See description above for ``verify`` mode.

.. option:: --solver-args, -a

    See description above for ``verify`` mode.

.. option:: --timeout

    See description above for ``verify`` mode.

.. option:: --select

    See description above for ``verify`` mode.

.. option:: --no-sat-print

    See description above for ``verify`` mode.

Unlike the previous invocation of the ``verify`` mode, you do not need to pass in the
location of the networks and datasets, as the cache already contains their locations.

Validating a verification cache
+++++++++++++++++++++++++++++++

The :code:`validate` command can then be used to check the status of a
verification cache as follows:

.. code-block:: bash

   vehicle validate \
    --cache my/project/robustness-cache

Vehicle will read the verification cache, and use its contents to find and rehash
the specification, networks and datasets that were used during the original
verification of the specification. It then prints the status of the cache:

- ``Status: verified`` if the hashes match those stored in the cache and every
  property in the specification was verified.
- ``Status: unverified`` if the hashes match but some property was not verified,
  or its queries have not been run.
- ``Status: unknown`` if any of the files have been moved or altered.

The same check can be run from Python, where ``vehicle_lang.validation.validate``, given the
cache opened with ``VerificationCache.open``, returns whether every property was verified, and raises a ``ResourceIntegrityError``
if any of the files have been moved or altered.

.. autofunction:: vehicle_lang.validation.validate

.. note::

    For obvious reasons, moving or renaming any of the networks or datasets
    or the original specification will result in the ``validate`` command failing.

Inspecting the queries
++++++++++++++++++++++

If you would like to inspect the queries for the solver generated by Vehicle, there are
two options:

  1. Call the ``compile`` command and omit the ``--cache`` argument entirely
     to print the queries to the command line.

  2. Generate the verification cache as described above, and look at the queries
     contained within it.

Limitations of verification
---------------------------

As you might expect, verification is a very hard problem. Therefore there are
several limitations that users should be aware of.

.. _verifying-linearity-limitations:

Linearity
+++++++++

Quantified variables in the specification must be used in a linear manner.
For example, neither of the following is allowed:

.. code-block:: agda

  @network
  f : Tensor Real [2] -> Tensor Real [2]

  @property
  p1 : Bool
  p1 = forall x . x * x > 2 => f [ x , 2 ] >= 0.5

  @property
  p2 : Bool
  p2 = forall x y . x * y > 2 => f [ x , y ] >= 0.5

In ``p1`` the variable ``x`` is used to calculate a non-linear value ``x * x``,
and  in ``p2`` the variables ``x`` and ``y`` are used to create a non-linear
value ``x * y``.

In the case where you do try to verify a non-linear property, Vehicle will use
its sophisticated auxiliary type-system to help you pinpoint the source of the
non-linearity.

.. _verifying-quantifier-limitations:

Quantifiers
+++++++++++

While verifiers can be used to verify both universal properties (i.e. with ``forall``)
and existential properties (i.e. with ``exists``) they cannot verify properties with
*alternating* quantifiers where one type of quantifier is used within the scope of the
other type of quantifier. Here are some examples.

.. code-block:: agda

  @network
  f : Tensor Real [2] -> Tensor Real [1]

  @property
  good1 : Bool
  good1 = forall x . f x ! 0 >= 0.5

  @property
  good2 : Bool
  good2 = exists x . f x ! 0 >= 0.75

Property ``good1`` and ``good2`` can both be verified as they each only use a single
type of quantifier.

.. code-block:: agda

  @property
  bad1 : Bool
  bad1 = forall y . exists x . f x == y

In contrast property ``bad1`` cannot be verified as it contains a alternating ``forall``
and ``exists``.

.. code-block:: agda

  @property
  good3 : Bool
  good3 = (forall x . f x ! 0 >= 0.5) and (exists y . f y ! 0 >= 0.75)

However, property ``good3`` can be verified even though it contains both a ``forall``
and an ``exists`` as the quantifiers are not alternating (i.e. it can split into
two to form ``good1`` and ``good2``.)

.. code-block:: agda

  @property
  bad2 : Bool
  bad2 = forall x . not (forall x . f x != y)

Note, that as shown by property ``bad2`` alternating quantifiers is not a syntactic
property but a logical one. This property can also not be verified despite only
containing ``forall`` quantifiers. This is because under the rules of classical
first order logic, ``bad2`` is logically equivalent to ``bad1``.

In the case where you do try to verify a property with alternating quantifiers,
Vehicle will use its sophisticated auxiliary type-system to help you pinpoint the
source of the alternation.

Network architecture
++++++++++++++++++++

Verifiers tend to only support certain layer types and activation functions.
At the moment Vehicle doesn't perform any compatability checking, so please
consult the solver's own documentation.

Performance
+++++++++++

Verification has been shown to be an NP-complete problem so in the worst-case
all verification algorithms will take an infeasibly long time to run.
However, as with many NP-complete algorithms, in the common case performance
can be surprisingly good.

How long it takes to verify a property depends on several factors:

  1. The complexity of the property. The more SAT queries that a property
  is compiled down to, the longer it will take to verify them all. Language
  features that are likely to increase the number of queries generated are

    i. ``if`` statements
    ii. ``and`` statements underneath a ``forall`` quantifier
    iii. ``or`` statements underneath a ``exists`` quantifier

  2. The complexity of the network. The larger the number of nodes in the
  network, the longer it will take the solver to run the query.
  In general, networks with a small number of wide layers will be easier to
  verify than networks with a large number of narrow layers.

  3. How "close" the network is to satisfying each query. If a query is easily
  satisfiable, or easily non-satisfiable then the solver will return an
  answer quickly. The closer to the boundary the network lies with respect to
  the query, the longer it will take the solver to make a decision.
  Unfortunately this is almost impossible to quantify to advance.
