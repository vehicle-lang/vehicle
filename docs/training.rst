Training with a specification
=============================
Vehicle compiles each ``@property`` in your specification into a callable loss function,
written using either PyTorch or TensorFlow.

Loss functions are loaded with ``load_loss_functions`` from ``vehicle_lang.training``, and
counter-examples and witnesses are searched for with ``search`` from ``vehicle_lang.searching``.
The differentiable logics that they can be compiled with live in ``vehicle_lang.common``. Which library the loss functions use is chosen by passing a
backend to them via ``backend``: either ``vehicle_lang.backend.pytorch.PyTorchBackend()`` or
``vehicle_lang.backend.tensorflow.TensorFlowBackend()``. Only the library of the backend that is
used needs to be installed.
The ``vehicle_lang.backend.onnx`` namespace is reserved for future ONNX-specific helpers.


.. _loading-declarations:

Loading declarations
--------------------

Feed a ``.vcl`` file to ``load_loss_functions``, along with the backend to compile it for. Each property becomes a callable entry whose signature mirrors the ``@network`` declarations referenced inside that property:

.. code-block:: python

   import vehicle_lang.common as vcl
   from vehicle_lang.backend.pytorch import PyTorchBackend
   from vehicle_lang.training import load_loss_functions

   declarations = load_loss_functions(
       "spec.vcl",
       backend=PyTorchBackend(),
       logic=vcl.VehicleDifferentiableLogic(),  # optional, defaults to DL2
   )

   constraint_loss_fn = declarations["output_bounded"]

Each callable returned by ``load_loss_functions`` has a signature that mirrors the ``@network`` declarations referenced inside that property. Pass a Python callable for each network so the loss function can evaluate (and differentiate through) your model. A typical PyTorch training step looks like this:

.. code-block:: python

   import torch

   model = torch.nn.Sequential(
       torch.nn.Linear(1, 8),
       torch.nn.ReLU(),
       torch.nn.Linear(8, 1),
   )
   optimizer = torch.optim.Adam(model.parameters(), lr=1e-2)

   alpha = 0.5  # Blend task and constraint losses

   for epoch in range(num_epochs):
       for x_batch, y_batch in train_loader:
           optimizer.zero_grad()

           preds = model(x_batch)
           task_loss = torch.nn.functional.mse_loss(preds, y_batch)

           constraint_loss = constraint_loss_fn(model)
           total_loss = alpha * task_loss + (1.0 - alpha) * constraint_loss

           total_loss.backward()
           optimizer.step()

Here ``train_loader`` can be any ``torch.utils.data.DataLoader`` that yields ``(x_batch, y_batch)`` pairs, and the ``network`` callable must match the type you declared for the Vehicle network so gradient-based samplers can evaluate it.

TensorFlow works the same way—load the declarations with ``TensorFlowBackend()`` and call the compiled property inside a ``tf.GradientTape`` so gradients flow through both the task loss and the constraint loss:

.. code-block:: python

   import vehicle_lang.common as vcl
   from vehicle_lang.backend.tensorflow import TensorFlowBackend
   from vehicle_lang.training import load_loss_functions

   declarations = load_loss_functions(
       "spec.vcl",
       backend=TensorFlowBackend(),
       logic=vcl.VehicleDifferentiableLogic(),
   )
   constraint_loss_fn = declarations["output_bounded"]

   with tf.GradientTape() as tape:
       preds = model(x_batch)
       task_loss = tf.reduce_mean(tf.square(preds - y_batch))
       constraint_loss = constraint_loss_fn(network)
       total_loss = alpha * task_loss + (1.0 - alpha) * constraint_loss

   grads = tape.gradient(total_loss, model.trainable_variables)
   optimizer.apply_gradients(zip(grads, model.trainable_variables))

By combining your usual task loss with the constraint losses returned by Vehicle, you ensure the optimiser simultaneously keeps the model on task and enforces the specification.

Note that calling ``constraint_loss_fn()`` will require passing the relevant parameters, datasets, and networks that are mentioned in the specification, other than any parameters whose values were provided when loading it (see :ref:`below <loss-parameters>`). This includes inferred parameters. For example, the size of a dataset can be inferred by the specification at compile time, and therefore may be tagged with ``infer=True``. However, since the dataset is passed to the loss backend at runtime, this value cannot currently be inferred. Therefore, it must still be passed explicitly as a parameter.

.. _loss-parameters:

Parameters
----------

There are two ways of giving a value to a ``@parameter`` used by a property,
depending on whether the value needs to change while the loss functions are used.

**Fixed values.** If the value of a parameter will not change, pass it to
``load_loss_functions`` via ``parameters``:

.. code-block:: python

   declarations = load_loss_functions(
       "spec.vcl",
       backend=PyTorchBackend(),
       parameters={"epsilon": 0.1},
   )
   constraint_loss_fn = declarations["output_bounded"]
   loss = constraint_loss_fn(model)  # no `epsilon` argument

The value is inlined into the loss functions when the specification is compiled,
which allows Vehicle to simplify them, and so the loss functions no longer take
the parameter as an argument. As the value is passed to the compiler, it must be
a boolean or a number (e.g. an ``int``, ``float`` or ``fractions.Fraction``), and
not, for example, a tensor. To use a different value, load the specification again.

**Changing values.** If the value of a parameter needs to change while the loss
functions are used, e.g. to follow a schedule during training, or if it is a
tensor, do not pass it to ``load_loss_functions``. The loss functions then take the
parameter as an argument, and so its value can be different in every call:

.. code-block:: python

   declarations = load_loss_functions("spec.vcl", backend=PyTorchBackend())
   constraint_loss_fn = declarations["output_bounded"]
   for epoch in range(num_epochs):
       loss = constraint_loss_fn(model, epsilon=schedule(epoch))

The parameters of a differentiable logic, such as ``qllTemperature`` of the
``QLLAdditive`` logic, work in the same way. Their fixed values can also be
provided when creating the logic, e.g.
``vcl.QLLAdditiveDifferentiableLogic(qllTemperature=1)``, instead of via
``parameters``. It is an error to provide different values for the same parameter
in both places.

Logic selection
---------------

By default, Vehicle compiles properties into loss functions using the ``DL2`` differentiable logic. You can select a different logic by passing the ``logic`` argument to ``load_loss_functions``. Available options are:

- ``vehicle_lang.common.DL2DifferentiableLogic()`` (default)
- ``vehicle_lang.common.VehicleDifferentiableLogic()``
- ``vehicle_lang.common.QLLAdditiveDifferentiableLogic(qllTemperature=...)``, where the value
  of ``qllTemperature`` is optional (see :ref:`parameters <loss-parameters>`).
- ``vehicle_lang.common.CustomDifferentiableLogic(name, **parameters)``, where ``name`` is the
  name of a differentiable logic, either declared in the specification or one of the
  builtin ones, and ``parameters`` are optional fixed values for the parameters it
  depends on, e.g. ``CustomDifferentiableLogic("QLLAdditive", qllTemperature=1)``
  (see :doc:`language/differentiable-logics`).

The ``logics`` field of the output of ``vehicle list``
lists all the logics that can be selected, along with the parameters each depends on.


Custom samplers
---------------

Properties with quantifiers like `forall` or `exists` need to explore the input space to find satisfying or violating examples. The strategy used to find these examples can be customised by passing different samplers to the backend.

Pass a ``samplers`` dictionary if you want to override the default implementation, which is just a `defaultdict` mapping to the default implementation of a sampler. The keys in the dictionary are the names of the variables being sampled, and the values are instances of the sampler class for the backend being used (``PyTorchSampler`` or ``TensorFlowSampler``). For example, to provide a custom sampler for a variable named ``images`` in PyTorch, you could do:

.. code-block:: python

   custom = {"images": MySampler()}

   declarations = load_loss_functions(
       "spec.vcl",
       backend=PyTorchBackend(),
       samplers=custom,
   )



Searching for counter-examples
------------------------------

As well as training, the same machinery can be used to search for counter-examples
to (or witnesses of) the properties in a specification, using gradient descent.
This can be a quick way to find out whether a network violates a property before
trying to verify it.
Unlike verification, the search is not exhaustive: if no counter-example is found,
that does not mean that the property holds.

Searching takes two steps. ``compile_search`` compiles the specification for search into
a cache, using the logic whose losses are minimised, and returns the cache, a
``vehicle_lang.searching.SearchCache``. ``search`` then searches the cache, given the backend to
search with and the implementations of the networks, datasets and parameters used by the
properties:

.. code-block:: python

   import vehicle_lang.common as vcl
   from vehicle_lang.backend.pytorch import PyTorchBackend
   from vehicle_lang.common.progress import Falsified, PropertyFinish
   from vehicle_lang.searching import compile_search, search

   cache = compile_search(
       "spec.vcl",
       "spec-cache",
       logic=vcl.VehicleDifferentiableLogic(),
   )
   for event in search(
       cache,
       backend=PyTorchBackend(),
       networks={"network": model},
       num_restarts=5,
   ):
       if isinstance(event, PropertyFinish) and isinstance(event.result, Falsified):
           counterexample = event.result.counterexample()
           print(f"{event.property_address}: found {counterexample.variables}")

The same cache can be searched any number of times, e.g. with different networks, and
a cache that has already been compiled can be opened with ``SearchCache.open("spec-cache")``.
The cache may also be compiled for verification, and the result of each property is
recorded in it.

``search`` returns a run that yields the same progress events as ``verify`` (see :doc:`verifying`),
described in ``vehicle_lang.common.progress``, so the same code can consume either.
As with ``verify``, the run can also be iterated over asynchronously, without blocking the
event loop, and cancelled, in which case it stops once the query that it is searching is finished.
The result of each property, in its ``PropertyFinish`` event, is ``Falsified`` if a
counter-example to a ``forall`` was found, and ``Verified`` if a witness of an ``exists``
was found, in which case the values of the quantified variables are tensors of the
backend's library.
Otherwise it is ``Inconclusive``, as the search is not exhaustive.

To search only some of the properties or queries, pass ``select``, e.g. ``select=["robust[3]"]``,
as for ``verify`` (see :ref:`selecting`). The queries of ``search`` are numbered separately from
those of ``verify``, so a query of one cannot be selected by its number in the other.

Each query is searched up to ``num_restarts`` times, each time from a different random
starting point, until a counter-example or witness is found.

The starting points are chosen at random within the bounds that the property places
on each quantified variable, e.g. ``0 < x < 1`` in ``forall x . 0 < x < 1 => ...``.
As with training, the strategy used for each variable can be customised by passing
a ``samplers`` dictionary.
By default, each variable is optimised along a single trajectory of 10 steps.

To search with TensorFlow instead, pass ``backend=TensorFlowBackend()``.

Unlike when training, every parameter used by the properties must be given a value
when searching. The values of the parameters of the logic can be provided when
creating it, e.g. ``vcl.QLLAdditiveDifferentiableLogic(qllTemperature=1)``, in which
case they are inlined when compiling, or via the ``parameters`` of ``search``, in which
case they are used as they are, and so must be tensors.

Records
-------

Records annotated with ``@tensor`` (see :ref:`tensor records <tensor-records>`)
are passed to and from Python as their underlying tensors.
For example, given the following specification:

.. code-block:: agda

   @tensor
   record Measurements where
     { temperature : Real
     , pressure    : Real
     , humidity    : Real
     }

   @tensor
   record Forecast where
     { rain : Real
     , sun  : Real
     }

   @network
   predict : Measurements -> Forecast

   @dataset
   history : Vector Measurements 1000

the Python callable passed for ``predict`` will be called with a tensor of
shape ``(3,)`` and should return a tensor of shape ``(2,)``, where the entries
of the tensors are the values of the fields in the order in which they are declared.
Likewise, the value passed for ``history`` should be either a single tensor of shape
``(1000, 3)`` or a sequence of 1000 tensors of shape ``(3,)``.

The way that quantified variables are sampled depends on the type of the variable:

- a variable whose type is a record annotated with ``@tensor`` is sampled as
  a single tensor, under the name of the variable, e.g. ``x``.

- a variable whose type is any other record is split into one variable per field,
  each named after the path to the field, e.g. ``w.point.x``, and these
  are then sampled separately.

These are the names that should be used as the keys of the ``samplers``
dictionary described above.

Networks with multiple inputs (i.e. whose input type is a record that is not
annotated with ``@tensor``, see :doc:`language/networks`) are called with one
argument for each field of the input record, in the order in which the fields
are declared. For example, given the following specification:

.. code-block:: agda

   record Input where
     { image : Tensor Real [28, 28]
     , meta  : Measurements
     }

   @network
   classify : Input -> Tensor Real [10]

the Python callable passed for ``classify`` will be called as ``classify(image, meta)``,
where ``image`` is a tensor of shape ``(28, 28)`` and ``meta`` is a tensor of
shape ``(3,)``. If the network is declared to have batch dimensions, then they
are added to each of the inputs.

Networks with multiple outputs (i.e. whose output type is a record that is not
annotated with ``@tensor``) are not yet supported when training or searching.

Loss API reference
------------------

.. autofunction:: vehicle_lang.training.load_loss_functions

.. autofunction:: vehicle_lang.searching.compile_search

.. autoclass:: vehicle_lang.searching.SearchCache
    :members: open, folder, read_results

.. autofunction:: vehicle_lang.searching.search

.. automodule:: vehicle_lang.backend.pytorch
    :members: PyTorchBackend, PyTorchSampler, DefaultPyTorchSampler
    :undoc-members:

.. automodule:: vehicle_lang.backend.tensorflow
    :members: TensorFlowBackend, TensorFlowSampler, DefaultTensorFlowSampler
    :undoc-members:
