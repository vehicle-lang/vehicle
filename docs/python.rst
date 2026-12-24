Using Vehicle from Python
=========================

The Python package ``vehicle_lang`` gives access to everything that Vehicle can do
with a specification.
The simplest way to use it is through ``vehicle_lang.Specification``, which
compiles the specification as needed, into a cache that it manages:

.. code-block:: python

  from vehicle_lang import Specification
  from vehicle_lang.exporting import ITP

  spec = Specification("spec.vcl", backend="pytorch")

  # Train with the properties of the specification.
  losses = spec.generate_loss_functions()

  # Search for counterexamples to them.
  for event in spec.search(networks={"f": model}):
      print(event)

  # Verify them.
  for event in spec.verify(solver="path/to/solver", networks={"f": model}):
      print(event)

  # Export the verified specification to an interactive theorem prover.
  spec.export(ITP.Agda, output_file="Spec.agda")

The backend is the tensor library that the networks belong to, and that the
specification is compiled to.
It is given by name, and is either ``"onnx"``, ``"pytorch"`` or ``"tensorflow"``.
Training with and searching a specification need a backend that can optimise,
i.e. ``"pytorch"`` or ``"tensorflow"``, and a type checker such as
mypy reports calling ``generate_loss_functions`` or ``search`` on a
specification whose backend cannot, e.g. ``"onnx"``; at run time
they raise a ``TypeError``.
Verifying and exporting work with any backend.

The networks, datasets and parameters are given to each method, so that, for
example, a network can be verified after each epoch of training.

``search`` and ``verify`` return a ``Run``, which compiles the specification and
starts when it is iterated over, and produces progress events as it proceeds
(see :doc:`verifying`).
Both take a ``select`` argument to run only some of the properties or queries, e.g.
``select=["robust[3]"]`` (see :ref:`selecting`).

The cache is the folder in which the specification is compiled, and the results
of searching and verifying it are kept.
It can be given with the ``cache`` argument of ``Specification``, and otherwise
is a folder under ``VEHICLE_PATH`` (by default ``~/.vehicle``) that is
determined by the absolute path of the specification.
``export`` raises a ``SpecificationNotVerifiedError`` unless every property of
the specification has been verified by ``verify``, and the specification,
networks and datasets are unchanged since.
``export_as_assumptions`` instead exports the properties as assumptions,
whether or not they have been verified.

Each step can also be done separately, with more control over it, using the
functions of ``vehicle_lang.training``, ``vehicle_lang.searching``,
``vehicle_lang.verification`` and ``vehicle_lang.exporting``, which are
described in :doc:`training`, :doc:`verifying` and :doc:`exporting`.
