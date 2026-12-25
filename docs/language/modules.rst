Modules
=======

|backendall_full|

.. contents::
   :depth: 1
   :local:

As a specification grows, it can be useful to split it between several files,
for example to share common definitions between several specifications.
Each file is a *module*, and a specification can use the declarations of
another module by importing it.

Importing a module
------------------

A module is imported by writing an :code:`import` statement at the top of the
file, before any declarations. For example, suppose the file ``Bounds.vcl``
contains:

.. code-block:: agda

  lower : Real
  lower = 0

  upper : Real
  upper = 1

  inBounds : Real -> Bool
  inBounds x = lower <= x <= upper

Then the specification ``spec.vcl`` in the same directory can import it and use
its declarations:

.. code-block:: agda

  import Bounds

  network f:
    input x:
      type = Real
    output y:
      type = Real

  property staysInBounds:
    definition = forall x . inBounds x => inBounds (f x)

A specification may import any number of modules, and modules may themselves
import other modules. Every module may use the operations of Vehicle's standard
library without importing anything.

Finding modules
---------------

Modules are found relative to the directory containing the specification
passed to Vehicle, rather than the directory of the module containing the
:code:`import` statement. The parts of a module's name separated by ``.``
correspond to directories, so that :code:`import Shapes.Box` imports the
module in the file ``Shapes/Box.vcl``. For example, the specification below
is laid out as:

.. code-block:: text

  spec.vcl
  Utils.vcl
  Shapes/
    Box.vcl

and both ``spec.vcl`` and ``Utils.vcl`` can import the module in ``Shapes/Box.vcl``
by writing :code:`import Shapes.Box`.

If no file exists for an imported module, then Vehicle reports an error giving
the file in which it expected to find the module.

What is compiled
----------------

When Vehicle compiles or verifies a specification, it uses the declarations of
the modules that the specification imports, but only the properties of the
specification itself are compiled or verified. Properties declared in an
imported module are ignored, which means that a module can contain properties
that are only checked when the module is used as a specification in its own
right.

Networks, datasets and parameters may be declared in an imported module, in
which case they are resources of any specification that uses them, and their
values are provided in the same way as if they had been declared in the
specification itself, e.g. :code:`--network f:model.onnx`. Similarly, a
differentiable logic declared in an imported module may be selected when
compiling the specification to a loss function.

Cached modules
--------------

The first time Vehicle type-checks a module, it saves the result in a file with
the extension ``.vclo`` next to the module, e.g. ``Shapes/Box.vclo``. Vehicle
uses this file to avoid type-checking the module again until it, or a module it
imports, changes. These files can safely be deleted at any time, and should not
be committed to version control.
