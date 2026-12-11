Training with a specification
=============================
Vehicle compiles each ``@property`` in your specification into a callable loss function. Use one of the backend modules (PyTorch or TensorFlow) to load the compiled declarations into Python.


.. _loading-declarations:

Loading declarations
--------------------

Feed a ``.vcl`` file to the backend-specific ``load_specification`` helper. Each property becomes a callable entry whose signature mirrors the ``@network`` declarations referenced inside that property:

.. code-block:: python

   import vehicle_lang as vcl
   from vehicle_lang.loss import pytorch as loss_pt

   declarations = loss_pt.load_specification(
       "spec.vcl",
       logic=vcl.VehicleDifferentiableLogic(),  # optional, defaults to DL2
   )

   constraint_loss_fn = declarations["output_bounded"]

Each callable returned by ``load_specification`` has a signature that mirrors the ``@network`` declarations referenced inside that property. Pass a Python callable for each network so the loss function can evaluate (and differentiate through) your model. A typical PyTorch training step looks like this:

.. code-block:: python

   import torch

   model = torch.nn.Sequential(
       torch.nn.Linear(1, 8),
       torch.nn.ReLU(),
       torch.nn.Linear(8, 1),
   )
   optimizer = torch.optim.Adam(model.parameters(), lr=1e-2)

   def network(x: torch.Tensor) -> torch.Tensor:
       return model(x.reshape(1, 1)).reshape(1)

   alpha = 0.5  # Blend task and constraint losses

   for epoch in range(num_epochs):
       for x_batch, y_batch in train_loader:
           optimizer.zero_grad()

           preds = model(x_batch)
           task_loss = torch.nn.functional.mse_loss(preds, y_batch)

           constraint_loss = constraint_loss_fn(network)
           total_loss = alpha * task_loss + (1.0 - alpha) * constraint_loss

           total_loss.backward()
           optimizer.step()

Here ``train_loader`` can be any ``torch.utils.data.DataLoader`` that yields ``(x_batch, y_batch)`` pairs, and the ``network`` callable must match the type you declared for the Vehicle network so gradient-based samplers can evaluate it.

TensorFlow works the same way—load the declarations through ``vehicle_lang.loss.tensorflow`` and call the compiled property inside a ``tf.GradientTape`` so gradients flow through both the task loss and the constraint loss:

.. code-block:: python

   import vehicle_lang as vcl
   from vehicle_lang.loss import tensorflow as loss_tf

   declarations = loss_tf.load_specification(
       "spec.vcl",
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

Note that calling ``constraint_loss_fn()`` will require passing the relevant parameters, datasets, and networks that are mentioned in the specification. This includes inferred parameters. For example, the size of a dataset can be inferred by the specification at compile time, and therefore may be tagged with ``infer=True``. However, since the dataset is passed to the loss backend at runtime, this value cannot currently be inferred. Therefore, it must still be passed explicitly as a parameter.

Logic selection
---------------

By default, Vehicle compiles properties into loss functions using the ``DL2`` differentiable logic. You can select a different logic by passing the ``logic`` argument to ``load_specification``. Available options are:

- ``vehicle_lang.DL2DifferentiableLogic()`` (default)
- ``vehicle_lang.VehicleDifferentiableLogic()``
- ``vehicle_lang.CustomDifferentiableLogic(name)``, where ``name`` is the name of a
  differentiable logic declared in the specification (see :doc:`language/differentiable-logics`).


Custom samplers and declaration context
---------------------------------------

Properties with quantifiers like `forall` or `exists` need to explore the input space to find satisfying or violating examples. The strategy used to find these examples can be customised by passing different samplers to the backend.

Pass a ``samplers`` dictionary if you want to override the default implementation, which is just a `defaultdict` mapping to the default implementation of a sampler. The keys in the dictionary are the names of the variables being sampled, and the values are instances of the appropriate sampler class for the backend (``PyTorchSampler`` or ``TensorFlowSampler``). For example, to provide a custom sampler for a variable named ``images`` in PyTorch, you could do:

.. code-block:: python

   custom = {"images": MySampler()}
   context = {"model": model, "epsilon": 0.1}

   declarations = loss_pt.load_specification(
       "spec.vcl",
       samplers=custom,
       declaration_context=context,
       declarations=["output_bounded"],
   )



Searching for counter-examples
------------------------------

As well as training, the same machinery can be used to search for counter-examples
to (or witnesses of) the properties in a specification, using gradient descent.
This can be a quick way to find out whether a network violates a property before
trying to verify it.
Unlike verification, the search is not exhaustive: if no counter-example is found,
that does not mean that the property holds.

Use the ``search`` function from the backend module, passing the implementations
of the networks, datasets and parameters used by the properties:

.. code-block:: python

   import vehicle_lang as vcl
   from vehicle_lang.loss import pytorch as loss_pt

   results = loss_pt.search(
       "spec.vcl",
       logic=vcl.VehicleDifferentiableLogic(),
       networks={"network": model},
       num_searches=5,
   )

   for property_name, searches in results.items():
       for samples in searches:
           if samples:
               print(f"{property_name}: found {samples[0]}")

The search for each property is repeated ``num_searches`` times, each time from a
different random starting point.
The result maps the name of each property to a list with one entry for each search.
Each entry is a list of samples, where each sample is a dictionary mapping the names
of the quantified variables to their values.
The list is empty if that search did not find a counter-example (for a ``forall``
property) or witness (for an ``exists`` property).

The starting points are chosen at random within the bounds that the property places
on each quantified variable, e.g. ``0 < x < 1`` in ``forall x . 0 < x < 1 => ...``.
As with training, the strategy used for each variable can be customised by passing
a ``samplers`` dictionary.
By default, each variable is optimised along a single trajectory of 10 steps.

The TensorFlow backend provides the same function as ``vehicle_lang.loss.tensorflow.search``.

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

Networks with multiple inputs or outputs (i.e. whose input or output type is a
record that is not annotated with ``@tensor``) are not yet supported when training.

Loss API reference
------------------

.. automodule:: vehicle_lang.loss.pytorch
    :members: load_specification, search, PyTorchSampler, DefaultPyTorchSampler
    :undoc-members:

.. automodule:: vehicle_lang.loss.tensorflow
    :members: load_specification, search, TensorFlowSampler, DefaultTensorFlowSampler
    :undoc-members:
