# Changelog for Vehicle

## Next release

### Availability

* **Breaking:** Dropped support for Python 3.10 as it is officially end-of-life. Python 3.11 is now the minimum supported version.

* **Breaking:** Dropped distribution for `musllinux` wheels as there are no TensorFlow or PyTorch `musllinux` wheels available. Vehicle can therefore no longer be installed from PyPI on Linux distributions based on musl, such as Alpine.

* **Breaking:** `vehicle_lang[tensorflow]` can no longer be installed on Intel Macs, as `vehicle_lang` now depends on `onnx>=1.23`, which cannot be installed alongside TensorFlow 2.16.2, the last release of TensorFlow for Intel Macs.

* Added support for Python 3.14. The free-threaded build is not currently supported.

### Language changes

#### Declaration syntax

* **Breaking:** The `@network`, `@dataset`, `@parameter` and `@property` annotations have been replaced by declarations of the form:
```
network classifier:
  input image:
    type = Tensor Real [28, 28]
  output scores:
    type = Tensor Real [10]

dataset trainingImages:
  type = Vector (Tensor Real [28, 28]) n

parameter n:
  type = Nat
  inferable = True

property robust:
  type = Vector Bool n
  definition = foreach i . robustAround (trainingImages ! i)
```
  The option `infer` of parameters is now called `inferable`. The `type` of a property may be omitted if it can be inferred.

* Networks with several inputs or outputs can now be declared directly, by giving several `input`s or `output`s. The network `f` then takes a value of the generated record type `f'Input` and returns a value of the generated record type `f'Output`, which have a field for each input and output.

* Records are now declared as:
```
record Pair:
  x : Real
  y : Real
```

* Differentiable logics are now declared using `differentiableLogic`, e.g.
```
differentiableLogic MyLogic:
  trueElement = -infinity
  falseElement = infinity
  ...
```

#### Precedence changes

**Breaking**: The precedence of several operators has changed to match common conventions in other programming languages. Some existing specifications without brackets may change meaning, so we recommend checking any that use these operators:

* `and` now binds tighter than `or`, so `a and b or c` means `(a and b) or c` whereas previously it was interpreted as `a and (b or c)`.

* `not` now binds looser than function application, `!` and comparisons, but tighter than `and` and `or`, so `not f x` means `not (f x)`, `not xs ! 0` means `not (xs ! 0)` and `not x > 0` means `not (x > 0)`.

* `::` now binds tighter than comparisons, so `x :: xs == ys` means `(x :: xs) == ys`.

* `^` is now right associative, so `2 ^ 3 ^ 2` means `2 ^ (3 ^ 2)`, and the exponent may be negated, e.g. `x ^ -1`.

* `-` now binds looser than `^`, so `- x ^ 2` means `- (x ^ 2)`.

#### Multiple files

* Specifications can now be split between multiple files.

* The statement `import A.B` at the top of a file imports the module in the file `A/B.vcl`, relative to the directory containing the specification.

* Note that only the properties in the primary specification itself are compiled, not those of the modules it imports.

#### Tensor-like records

* Added tensor records, which allow tensors whose indices each have their own meaning to be represented as records, e.g.
```
tensor record Measurements:
  temperature : Real
  pressure    : Real
  humidity    : Real
```

* Such records can be used anywhere where a normal tensor would be, including as the input and output of networks and fields can then be referred to by name (e.g. `x.humidity` rather than `x ! 2`).
```
network predict:
  input x:
    type = Measurements
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = forall x . 0 <= x.humidity <= 0.1 => predict x ! 0 <= 0.1
```

* The loss and verification backends compile such records down to their underlying tensors (e.g. `Measurement` -> `Tensor Real [3]`), while ITP backends use the record interface.

#### Enums

* Added finite enumeration types, e.g. `enum Colour = Red | Green | Blue`.

* Values of an enum can be compared with `==` and `!=`, quantified over, and used as record fields and as elements of tensors.

* Enums are not yet supported by the Rocq, Isabelle and Imandra backends.

#### Lists of properties

* Added the syntax `foreach x in xs . e`, which builds a list by evaluating `e` for each element `x` of the list `xs`. It is equivalent to `map (\x -> e) xs`.

* Properties can now be lists of booleans, i.e. have type `List Bool`, including when nested with other lists and vectors. Each element of the list is reported on individually. This allows the property of each element of a dataset to be stated without declaring the size of the dataset, e.g.
```
dataset testData:
  type = List (Tensor Real [28, 28])

property robust:
  type = List Bool
  definition = foreach image in testData . robustAround image
```

#### Datasets of records

* Datasets can now contain records whose fields have different types, e.g. an image and its label:
```
record Example:
  image : Tensor Real [28, 28]
  label : Index 10

dataset trainingData:
  type = Vector Example n
```

* The values of each field are provided in a separate file, e.g. `--dataset trainingData.image:images.idx --dataset trainingData.label:labels.idx`. An error is reported if the files contain different numbers of values. When training or searching from Python, the dataset is instead a sequence of dictionaries from the names of the fields to their values.

* Fixed an internal error when a vector of records is indexed into using a quantified variable.

#### Improvements to quantification

* Quantification over `Bool` is now allowed.

* Quantification over records is now allowed as long as each of the fields is also quantifiable over, e.g.
```
record Point:
  x : Real
  y : Real

record ColouredPoint:
  pt : Point
  colour  : Index 3

network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [1]

property r:
  definition = exists (w : ColouredPoint) . w.colour == 1 and f [w.pt.x, w.pt.y] ! 0 > 0
```

#### Syntactic improvements

* Tensors can now have elements of type `Index n`, e.g. `Tensor (Index 10) [100]`.

* Rational literals can now be written in scientific notation, e.g. `1e-3`. Previously `1e-3` was silently parsed as `1 e - 3`.

* Record literals can now be passed directly as function arguments without surrounding
  parentheses, e.g. `f { x = a, y = b }`.

* Record accesses can now be passed directly as function arguments, e.g. `f p.x p.y` now means `f (p.x) (p.y)`.

* `let`, `if`, lambdas and quantifiers can now be used without brackets as the last operand of any operator and in the branches of an `if`, e.g. `1 + if c then 1 else 2`, `p and let y = 2 in y > 0` and `not exists x . x > 0`.

* The `.` after the variables of a quantifier may now be immediately followed by the body, e.g. `forall (x : Real).x > 0` and `forall x .x > 0` previously failed to parse.

* Added the `mapTensor` function, which applies a function to every element of a tensor, whatever its rank, e.g.
  `mapTensor (\v -> 2 * v) x` doubles every element of `x : Tensor Real [2, 3]`. It is not yet supported by the ITP backends.

### Type-checker changes

* We now produce multiple error messages instead of one-at-a-time.

* Major improvements to the readability of typing errors.

* Bugs fixed: previously  numeric literals could not be used as the exponent of `^`, e.g. `x ^ 2` previously failed to type-check with the error `'Real' is not equal to 'Real'`.

### Training backend changes

* **Soundness**: Fixed a bug where loss functions combined a loss with a boolean that does not depend on a network or quantified variable was compiled incorrectly.
For example `False and l`, had the loss of a true property rather than of a false one.
In the definition of `advises` in the MNIST robustness example, `forall j . j != i => f x ! i > f x ! j`, only constrained the score of `i` against itself rather than against every other label.

* Loss function generation now supports specifications with:
  - arbitrary records
  - networks with multiple inputs.

* A new builtin differentiable logic `QLLAdditive`.
  The logic depends on the parameter `qllTemperature`, whose value only needs to be provided when `QLLAdditive` is the selected logic.
  Its value can be fixed when creating the logic in Python, e.g. `QLLAdditiveDifferentiableLogic(qllTemperature=1)`, or otherwise passed to the loss functions when they are called, e.g. `loss_fn(qllTemperature=1, ...)`.

* Fixed internal error thrown during loss function execution when a declaration in the specification had the name of a Python keyword.

* Fixed the compiler looping forever, or throwing an internal error, when a function that contains a quantifier used part of one of its parameters, e.g. `robust e = forall x . f x ! 0 >= e.weight` or `robust xs = forall x . f x ! 0 >= xs ! 0`.

* Fixed an internal error when using `forall .. in` or `exists .. in` to quantify over a list when the body of the quantifier uses a network.

### Search backend changes

* **Soundness**: fixed a bug where `search` could miss counter-examples to comparisons between tensors, e.g. for `forall x . f x <= [1, 2]` it only searched for an `x` that violated the comparison for every element of the tensor, rather than for any element.

* Search now supports specifications with properties over vectors and tensors of `Bool`s.

* Fixed a bug where `search` started a quantified variable that the specification leaves unbounded, e.g. the `y` in `exists x y . 0 <= x <= 1 and ...`, at an infinite or undefined value, so that the variables searched before it could not be optimised.

### Solver backend

* **Breaking:** The command-line command `vehicle compile queries` now takes the folder of the verification cache to write to with `--cache` (or `-c`), rather than with `--output`, as for `vehicle verify`.

* **Breaking:** The command-line command `vehicle compile queries` no longer has the `--format` option, as specifications are now always compiled to VNNLIB queries. Queries are translated to Marabou's own format when they are verified with Marabou.

* **Soundness:** Fixed a bug where a query was sometimes passed to the solver even though the bounds on some of its network input elements were inconsistent (e.g. `0 <= x <= 1 and x >= 31`). Such queries are now correctly detected as unsatisfiable without calling the solver. Previously, Marabou could incorrectly return a witness or counter-example for them.

* **Soundness:** Fixed a bug where the negation of a comparison between tensors inside a `forall .. in` or `exists .. in` was compiled incorrectly, e.g. for `forall x . forall i in xs . f x <= [1, 2]` the solver only searched for counter-examples that violated the comparison for every element of the tensor, rather than for any element. Properties could therefore be incorrectly reported as verified.

* **Soundness:** Fixed a bug where compiling a specification into an existing verification cache left the results of the previous verification in it, so `vehicle validate` could report the new properties as verified before they had been. The files of the previous compilation, and its results, are now deleted before the new ones are written. To avoid deleting other files, compiling into a non-empty folder that is not a verification cache is now an error.

* **Soundness:** Fixed a bug where `!=` between tensors was compiled incorrectly for Marabou, e.g. for `forall x . f x == [1, 2]` the solver only searched for counter-examples in which every element of `f x` was at most, or every element was at least, the corresponding element of `[1, 2]`. Properties could therefore be incorrectly reported as verified.

* Specifications containing `!=` between real numbers or tensors can now be compiled to VNNLIB queries. Previously this was an error.

* Networks with multiple inputs and/or outputs are now supported when compiling to VNNLIB queries. Note that Marabou does not support such networks, and an error is now reported if it is used.

* The values of inferable parameters can now be inferred from the sizes of the inputs and outputs of a network, which are read from its ONNX file, e.g.
```
parameter n:
  type = Nat
  inferable = True

network f:
  input x:
    type = Tensor Real [n]
  output y:
    type = Tensor Real [1]
```

* The VNNLIB queries produced now use the standard-compliant `real` type instead of `Real`.

* Fixed the following internal errors:
  - when `log`, `exp` or `^` was applied to a quantified variable in a comparison between reals, e.g. `f x ! 0 <= exp (x ! 0)
  - when arithmetic over a quantified variable appears inside `min` or `max`, e.g. `f x ! 0 <= min (x ! 0 + 1) 0.5`.
  - when the elements of a tensor are combined with a value that does not depend on the quantified index, e.g. `exists i . x ! i - x ! 0 < 0`.
  - when a property contains a non-linear constraint involving `exp` or `log`, or a power that is not rational (e.g. `2 ^ 0.5`). These are now reported as unsupported non-linear constraints.
  - when `reduceMin` or `reduceMax` is applied to a tensor that depends on a quantified variable or the output of a network, e.g. `f x ! 0 <= reduceMin x`.
  - when indexing into a boolean tensor computed from the output of a network, e.g. `nonNegative (f x) ! 0 ! 0` or `forall i j . nonNegative (f x) ! i ! j` where `nonNegative y = foreach i j . y ! i ! j >= 0`.

* `verify` takes a new `timeout` argument, the time limit in seconds for each query.

* `vehicle verify` now prints every witness and counterexample needed to decide a property, rather than only the last one found.

### ITP backends changes

* Using a feature that is not yet supported by a particular ITP backend (e.g. `transpose` in Agda, `exp` in Rocq) now reports a user-facing error pointing to the offending expression, rather than crashing with an internal developer error.

* Fixed an internal error when compiling specifications that use a `Bool` value as a proposition, e.g. `o.flag and (forall x . f x ! 0 > 0)` where `flag` is a record field of type `Bool`. The value is now converted where the backend requires it (e.g. `is_true` in Rocq, `T` in Agda).

#### Agda backend

* Fixed a bug where `not`, `and`, and `or` had the wrong precedences in the generated Agda code.

* Fixed a bug where equality test over indices and tensors inside `if` conditions generated invalid code.

#### Isabelle backend

* Fixed a bug where `not`, `and` and `or` were missing necessary brackets in the generated code, which could change the meaning of a property, e.g. `not (a and b)` was previously output as `\<not> a \<and> b`.

### Python API changes

#### Overall

* Added `vehicle_lang.Specification`, the simplest way to use a specification from Python. It is created with the path of the specification, the backend of the library that the networks belong to (`"onnx"`, `"pytorch"` or `"tensorflow"`). Its methods `generate_loss_functions`, `search`, `verify`, `export` and `export_as_assumptions` compile the specification as needed, into the cache, and take the networks, datasets and parameters. `generate_loss_functions` and `search` need a backend that can optimise, which type checkers check. See the new page "Using Vehicle from Python" in the documentation.

* **Breaking:** The old Python interface that is now used to implement the `Specification` class is now split into one module for each peice of functionality. Advanced users can therefore access individual functionality as follows:
  - `vehicle_lang.training` exports `load_loss_functions`;
  - `vehicle_lang.searching` exports `compile_search`, `search`;
  - `vehicle_lang.verification` exports `compile_queries`, `verify`;
  - `vehicle_lang.validation` exports `validate`;
  - `vehicle_lang.exporting` exports `export`, `export_as_assumptions`;

* **Breaking:** The declarations of a specification to compile can no longer be selected in Python: the `declarations` argument of `load_loss_functions`, `load_ast`, `compile_search` and `export_as_assumptions`, and now every declaration of the specification is compiled.

* Added a new folder `vehicle_lang.backends`. Within this folder are the backends for each of PyTorch and Tensorflow.

* Added a new ONNX backend, `ONNXReferenceBackend` in `vehicle_lang.backend.onnx.reference`, which evaluates specifications with the semantics of the ONNX operators, as given by the reference implementation of the ONNX specification. Unlike the PyTorch and TensorFlow backends, it is always installed, as `onnx` and `numpy` are now dependencies of `vehicle_lang`. It cannot be used to train with or search specifications.

#### Python Training API

* **Breaking:** `load_specification` has been renamed to `load_loss_functions`. It now requires that the backend training library is passed via a new `backend` argument, and the `path` argument in `load_loss_functions` has been renamed to specification`.

* **Breaking:** Samplers now give the starting value of their variable when the other variables are searched, so custom samplers must implement the new `initial_point(dims, lower_bound, upper_bound)` method.

* `load_loss_functions` now accepts parameter values via a new `parameters` argument, which are inlined into the loss functions so that they are no longer arguments of them.
The values of the parameters of a logic can also be provided when creating it, e.g. `CustomDifferentiableLogic("myLogic", p=1)`.
Parameters whose values need to change during training should not be provided, and can instead be passed to the loss functions when they are called.

#### Python Search API

* **Breaking:** The search API is now split into two steps to mirror the verification API:
  - `compile_search` compiles the specification for search into a cache, given the `logic` that `search` used to take, and returns a `SearchCache`.
  - `search` then performs the actual search in the cache, and records the result of each property in it, e.g. in `robust-0/search.vcl-result`.
The cache may be the same as the one used for verification, in which case the output and results of both are kept.

* **Breaking:** `search` now returns an iterator that yields the same progress events as `verify`, as the search proceeds, rather than returning a dictionary of samples at the end.

* **Breaking:** The `num_searches` argument to `search` has been replaced by `num_restarts`, the number of times that each query is searched for a witness, from a new random starting point, before it is reported as undecided.

* As with verification, the `search` function takes a training backend (currently either PyTorch or Tensorflow). This means that search is now available for TensorFlow in `vehicle_lang.loss.tensorflow`.

* `search` now accepts a `select` argument, which gives the properties and queries to search, as for `verify` (see below).

* The `search` function now gives a clear error if no value is provided for a network, dataset or parameter, rather than a `KeyError`.

#### Python verify API

* **Breaking:** `vehicle_lang.verification.verify` now verifies a verification cache, rather than a specification. A specification is first compiled to a cache with the new `compile_queries`, which takes the `networks`, `datasets`, `parameters` and `backend` that `verify` used to, and returns the cache, a `VerificationCache`.

* **Breaking:** The `properties` argument of `verify` has been replaced by `select`, and `backend` must now be given to `compile_queries`. `verify` now takes only the cache, the solver, `timeout`, `solver_args` and `select`.

* The new `select` argument of `verify`, also available for `Specification.verify` and `Specification.search`, gives the properties and queries to run. Each is a property (`"p"`), an element of one (`"p[3]"`) or a single query (`"p[3]:2"`).

* **Breaking:** The progress events from verification have been reworked to provide much more detailed information:
  - Every progress event now has a `timestamp`, the time at which it happened as given by `time.time()`, so that the time spent on a property or query can be measured from its start and finish events.
  - `PropertyStart` events now carry `total_queries`, the number of queries in the property, so that progress through a property can be shown.
  - `PropertyFinish` events now carry a `result`, which is `Verified`, `Falsified` or `Inconclusive`, in place of the `verified` field, which has now become a read-only property that is true only for `Verified`. The `evidence` of the result lists every quantified sub-property that was needed to decide the property, so e.g. `(exists x . ...) and (exists y . ...)` has a witness for both `x` and `y`. Each is either a `WitnessFound` or `CounterexampleFound`, with the quantified variables and their values, or a `NoWitnessExists` or `NoCounterexampleExists`. The evidence of an `Inconclusive` result lists the quantified sub-properties that were left undecided, each a `NoWitnessFound` or `NoCounterexampleFound`. For the common case of a single quantifier, `Verified.witness()` and `Falsified.counterexample()` give the `WitnessFound` or `CounterexampleFound` directly.
  - A property that is left undecided is reported as `Inconclusive`, and `vehicle verify` reports it as `unknown`. `SolverReturnedUnknown` has been removed.
  - A query that the solver reports it cannot decide (`unknown`) is now reported as a `QueryFinish` event with a `QueryUndecided` result, rather than as a `QueryError`, and the remaining queries are still run, as they may decide the property.
  - `QueryFinish` events now carry a `result`, which is `QuerySatisfied` (with the solver's raw satisfying assignment to the variables of the query, if any), `QueryUnsatisfiable` or `QueryUndecided`, in place of the `satisfied` field.
  - `QueryError` events now carry a structured `failure`, rather than only an error message.
  - New `QuerySkipped` event, which is reported for each query that is not run, with a `reason`: either the result of its property was decided without it (`SkipReason.NOT_NEEDED`), or it was not selected (`SkipReason.NOT_SELECTED`).

#### Python validate API

* **Breaking:** `vehicle_lang.validate` now takes a `VerificationCache`, and returns whether every property in it has been verified, and raises a `ResourceIntegrityError` (a `MissingResourcesError` or an `AlteredResourcesError`) if the specification, networks or datasets have been moved or altered since, rather than returning the JSON output of `vehicle validate` as a string.

* **Breaking:** `verify` and `search` now return a `Run` (from `vehicle_lang.common.progress`) that yields the progress events as they happen, rather than returning a list of them all at the end. A run can be iterated over either synchronously, with `for`, or asynchronously, with `async for`, without blocking the event loop. It can be cancelled from any thread with its `cancel` method, which stops the solver, and is also cancelled when iteration ends early, e.g. by leaving a `with` block around it or by cancelling the task that is iterating over it. To get the list of events as before, use `list(verify(...))`.

#### Threads and cancellation

* The Vehicle compiler is now run in a separate process, so it no longer blocks other Python threads. Functions such as `compile_queries` and `compile_search` can therefore be called in another thread, e.g. with `asyncio.to_thread`, without blocking a user interface, and several specifications can be compiled at the same time.

* `compile_queries` and `compile_search` can now be cancelled from another thread, using the new `cancellation` argument, which takes a `vehicle_lang.Cancellation`. They raise `vehicle_lang.Cancelled` if they are cancelled. Anything that other threads print while the compiler is running is no longer captured as if it were the output of the compiler.

* Cancelling a run of `Specification.verify` or `Specification.search` now also stops the specification from being compiled.

* Fixed `Ctrl+C` hanging Python if it was pressed while the compiler was running, and not raising `KeyboardInterrupt` after the compiler had first been run in a thread other than the main one. It now stops the compiler immediately.

* Fixed `Ctrl+C` hanging commands of the `vehicle` executable installed by the Python package, such as `vehicle compile` and `vehicle lsp`.

## v0.30.0

### General

* Removed support for building with GHC 9.2 and added support for building with GHC 9.14.

* The compiler now correctly locks files when reading and writing from the standard library,
  avoiding race conditions if multiple instances of the Vehicle compiler are called concurrently.

* Vim syntax files are now available under `tools/vim`.

### Command-line interface

* `vehicle verify` now accepts a `--select` option, which gives a property (`p`), element of a property (`'p[3]'`) or query (`'p[3]:2'`) to verify, and can be given multiple times. If it is not given then everything is verified.

* **Breaking:** the short form of `--version` is now `-V` rather than `-v`, as `-v` clashed with the `--solver` option of `vehicle verify`.

* The command-line interface now correctly handles Windows file paths that contain additional colons when parsing dataset and network filepaths.

* Global options such as `--no-warnings` can now be placed anywhere on the command line interface, e.g. `vehicle verify --no-warnings -s spec.vcl ...` previously failed.

* Improved auto-completion.

### Language

* You can now bind multiple variables with a single type, e.g. `forall (x y : Real) . ...` or `\(u v : Real) -> ...`.

* Quantifiers and `if` expressions can now be used without brackets as the right-hand operand of `and`, `or` and `=>`,
  e.g. `1 >= 0 and exists (x : Index 2) . x >= 0` and `x > 0 => if x > 1 then p else q`.
  As before, the body of the quantifier (or the `else` branch of the `if`) extends as far to the right as possible.

* The `else` branch of an `if` can now contain another `if`, a quantifier, a `let` or a lambda without brackets,
  so `if`s can be chained, e.g. `if i == 0 then 1.0 else if i == 1 then 2.0 else 0.0`.

### Type-checker

* Optimised the type-checker so that it now runs 40% faster.

* Improved various type-checker error messages to improve readability.

* Fixed an internal error when the type of an argument of an unused declaration could not be inferred, e.g. `f x = 0`.

### Loss backend

* Fixed various bugs that sometimes occurred when a quantifier appeared inside the body of another quantifier,
  e.g. `forall x . 0 <= x <= 1 => (exists z . f [x, z] ! 0 >= 0.5)`.

* Fixed a bug that occured when constructing sequences for which some elements had gradients and others did not, e.g. `[1.0, x]`.

* Fixed a bug that occured when one branch of an `if` had gradients and the other did not, e.g. `if c then x else 0.0`.

* Fixed a bug that sometimes occured when constructing bounds involving multiple variables, e.g. `forall x y . x ! 0  < y`.

### Solver backend

* Optimised solver backend, reducing compilation time by ~40% and memory requirements by ~30% across the board.

* Removed quadratic blow-up in compilation time and query-plan size when the same network is applied multiple times and for specs containing evaluable `if` statements.

* Datasets are now only read from disk once during compilation, and the hashes used to check whether networks and datasets have been altered since verification are now computed from the same contents used during compilation. A network or dataset file that cannot be read is now reported with the location of its declaration in the specification.

* The `.vcl-plan` files generated for large queries are about 70\% smaller.

* The files generated for tensors of properties no longer contain the special character `!` in their names, e.g. `robust!0-query1.txt` is now `robust-0-query1.txt`.

* Fixed bug where bounds over a variable used as input two networks weren't being
  shared properly, e.g. `forall v . 0 <= v <= 1 => f v <= g v`.

* Fixed rare bug where queries were sometimes generating more network applications than strictly needed.

* Fixed bug where the indices of a property in a multi-dimensional tensor of properties were sometimes displayed in reverse order and in the names of the generated `.vcl-plan` files.

* Fixed a bug where division by zero was performed even if under an `if` guard, e.g. `if x != 0 then 1/x else 1`.

* Fixed two internal errors which occured when indexing into a vectors of natural numbers.

* Fixed various internal errors which occured when performing complex combinations of indexing operations into vectors and tensors.

* Fixed an internal error that occurred when a nested index quantifier bounded a network input using a value
  obtained by further indexing into a higher-dimensional tensor, e.g. `forall i j . box ! i ! j ! 0 <= x ! i ! j <= 1`.

### Python backend

* Warnings generated by Vehicle are now printed to stderr when calling it via the Python bindings, rather than being silently discarded.

### All ITP backends

* The `vehicle export` command now allows you to pass dataset, parameter and network resources even if you are not going via a pre-existing verification cache.

### Rocq backend

* Fixed bug when compiling `let` expressions.

## v0.29.0

### Language

* Resource annotations are now parsed greedily, so that the following is now considered valid:
  ```
  @parameter
  x : Real

  a = 1
  ```

### Loss backend

* Introduced gradient-based counter-example search for properties. This can be used via the
  the `search` function in Vehicle's Python API, currently only available for the PyTorch module
  (the same can be implemented for the TensorFlow module in future).

* Added the `unbounded_search_distance` parameter to `DefaultPyTorchSampler` and
  `DefaultTensorFlowSampler`, which sets how far along an unbounded dimension that region extends
  (default: 10.0). The region is also available to custom samplers as `starting_region` on
  `PyTorchSampler` and `TensorFlowSampler`.

* Fixed bug in training where the sampler searched for the worst example, rather than the best example.
  Training should be much more effective now!

* Fixed bug preventing assertions with intra-tensor dependencies from being compiled e.g. `forall x . x ! 0 < x ! 1`.

* Fixed bug where some properties containing a `let` binding could not be compiled.

* Fixed bug where generated Python code sometimes had erroneous aliasing between variable names.

* Fixed bug that occurred when using `@parameter`s of type `Bool`.

* Fixed the default TensorFlow `Sampler` searching in the opposite direction to the PyTorch one.
  Both now descend the function they are given, which is what approximates the worst case.

* Fixed bug where samplers were not checking if a sampling domain was actually empty, e.g. `(1, -1)`, before running the underlying search procedure.

* Fixed bug where default `Sampler` implementations were returning `nan` when a quantified variable was
  unbounded, e.g. `forall x . p x`. Starting points are now drawn from a finite region around the
  bound that is finite, or around the origin when neither is.

### Solver backend

* Fixed error that occassionally happened with non-linear specifications.

### Agda backend

* Added the missing rational tensor minimum and maximum reductions used by generated Agda specifications.

* Made generated rational tensor division total, removing the unsatisfied `NonZero` instance requirement. As Agda rationals cannot represent Vehicle's infinities, division by zero uses the same finite zero fallback as empty extrema.

* Fixed bug where Agda library didn't type-check due to malformed transpose definition.

* Fixed bug where vector literals were compiled incorrectly, causing empty vectors to fail and multi-element vectors to lose elements.

* Fixed bug where tensor stacks and functional vectors generated malformed Agda code.

* Fixed bug where typed lambda and quantifier binders were generated with duplicate parentheses.

* Fixed bug where proposition-level natural equality and inequality were generating invalid comparison operators.

* Fixed bug where proposition-level comparisons between indices with different sizes were being incorrectly generated.

* Fixed bug where proposition-level rational tensor equality and inequality were generating undefined comparison operators.

* Fixed bug where generated natural-number comparisons conflicted with tensor comparison operators in scope.

* Fixed bug where tensor literals were being generated as functional vectors instead of tensors, including nested tensor literals.

* Fixed bug where generated applications were failing to parenthesize lambda and `let` expressions used in function position.

* Fixed bug where tensor lookups were generating unparseable Agda when the tensor operand contains an infix expression.

### Python bindings

* Fixed the error classes being unraisable through a `contextlib.contextmanager` on Python 3.11 and
  later, which replaced them with a `FrozenInstanceError`.

## v0.28.0

### Solver backend

* Fixed bug where VNNLIB 2.0 queries were incorrectly being generated with `equalTo` instead of `equal-to`.

### Loss backend

* Fixed the following bugs:
  - the translation of `==` and `!=` were incorrectly specified in the DL2Loss logic.
  - a few `Internal scoping` errors that occasionally occured.
  - in default `Sampler` implementations which weren't generating initial starting points with maximal randomness.
  - in default PyTorch `Sampler` implementation where PGD search wasn't being run correctly if the loss function was being called in a `torch.no_grad()` environment.
  - constraints with multiple quantified variables in them were being incorrectly added to the sampler domains.

* Generated Python code is now written out to a temporary directory which allows you to step through it as normal when you attach a debugger.

* Generated Python code preserves far more of the specification's original structure instead
of normalising it out.

* Quantified variables are no longer required to have a well-defined domain.
  e.g. instead of
  ```
  forall x . 0 < x < 1 => p x
  ```
  one can now write:
  ```
  forall x . 0 < x => p x
  ```
  or even:
  ```
  forall x . p x
  ```

* Non-differentiable comparisons are now handled correctly,
  e.g. if `i` and `j` are indices and `e` is some expression with gradients then
  ```
  i != j and e
  ```
  is now translated to
  ```
  where [[e]] (i != j) [[False]]
  ```
  where `[[e]]` represents the denotation computed using the provided differentiable logic.

* The compiler will now error if a quantified variable has no useful gradients associated with it, e.g. in the following where `f` is never actually used:
  ```
  @network
  f : Real -> Real

  @property
  p : Bool
  p = forall x . 0 <= x <= 1 => x ** 2 > 2
  ```

## v0.27.1

### Loss backend

* Fixed an occasional internal compiler error when using `@dataset`.

### ITP backend

* Fixed an internal compiler error when compiling non-Prop comparisons.

## v0.27.0

### General

* 50% speedup in compilation times across all backends.

* Added the `transpose` operator on tensors.
  See [tensors](docs/language/tensors.rst) for documentation.

### Loss backend

* BREAKING: all DifferentiableLogic implementations must now represent losses so that `false` is mapped to strictly larger values than `true`.

* BREAKING: correspondingly the `Sampler.get_loss` method in the Python bindings no longer takes a `minimise` parameter.

* The implementation of quantifier search has changed slightly so that samples returned by `Sampler` classes
  are no longer aggregated by the implementation `reduceConjunction` provided by the logic but instead the maximum value is taken.

### Solver backend

* BREAKING: removed the `--verifierLocation` option and have renamed the `--verifier` option to `--solver` in both the `vehicle verify` CLI command and the `verify` method in the Python bindings.
  Instead, you can now pass the file path directly to the `--solver` argument.
  The old behaviour of Vehicle searching for the solver via the PATH environment variable is still present.
  Therefore if `Marabou` is on your system path, you can pass either `--solver Marabou` or `--solver my/path/to/Marabou` and either should work.

* Added support for any VNN-LIB 2.0 compatible solver. Simply pass a reference to the executable via the `--solver` argument.

### ITP backends

* Fixed bug where the Isabelle backend mis-compiled declarations referencing `@network`, `@dataset`, or `@parameter` resources (#1195).

## v0.26.1

### General

* Fixed bug where comparisons of tensor inequalities underneath `exists` was being compiled incorrectly in both solver and loss backends.

## v0.26.0

### Language

* BREAKING: with the introduction of `infinity` to the language in `v0.25` all reduction operations have
  sensible zero-dimensional values. Therefore the following operations no longer take the identity element
  as an argument, i.e.:
  ```
  reduceAdd e xs -> reduceAdd xs   (if 0D returns 0)
  reduceMul e xs -> reduceMul xs   (if 0D returns 1)
  reduceMin e xs -> reduceMin xs   (if 0D returns infinity)
  reduceMax e xs -> reduceMax xs   (if 0D returns -infinity)
  reduceAnd e xs -> reduceAnd xs   (if 0D returns True)
  reduceOr  e xs -> reduceOr  xs   (if 0D returns False)
  ```

* Added the operators:
  ```
  ^ : Tensor Real ds -> Real -> Tensor Real ds
  log : Tensor Real ds -> Tensor Real ds
  exp : Tensor Real ds -> Tensor Real ds
  ```
  Note that these operators are currently only supported by the loss backend.

### Loss

* BREAKING: Differentiable logics are now referenced in the Python bindings via: `VehicleDifferentiableLogic()` instead of `DifferentiableLogic.Vehicle`.

* Added the ability to call a custom differentiable logic via the new class `CustomDifferentiableLogic(name)`.

* Fixed bugs where:
  - specs with multiple quantified values would sometimes have the variables switched around in the generated code.
  - negations were occasionally being translated with the wrong dimensions.
  - `const` wasn't being correctly translated.
  - Tensorflow and PyTorch code was occasionally being generated with invalid `-1` dimensions.
  - logics that depended on `@parameter` were not supported.

* Added better support for `Vector` operations, e.g. the `mnist-robustness` specification.

### Verification

* Verification cache now uses absolute paths. This means that the verification cache can no longer be moved, however it does mean that
the ITP backend code can be invoked from any location.

### Agda backend

* Upgraded to v2.3 of the Agda Standard Library.

* Fixed a few minor bugs in the translation of Agda.

## v0.25.1

### Rocq backend

* Pinned to latest version of MathComp.

## v0.25

### Language

* Improved language documentation to show per-backend support.

* Added undocumented operations to language documentation.

* Added support for `infinity : Real` to language. Note only works for
  loss function backend currently as it is primarily designed to be used in differentiable logics.

### Rocq backend

* Reworked the tensor representation to use the new `tensor` module from
  mathcomp 2.6.0; generated specifications now use the `'nT[R]_[n1, .., nk]`
  / `'sT[R]` shorthand notations.

* Generated `@property` declarations now integrate with the verification
  cache: when `--cache` is supplied, properties are emitted as
  `Lemma p : <type>. Proof. vehicle_validate "...". Qed.` instead of
  bare `Axiom`s. The new `vehicle_validate` tactic (provided by
  `vehicle-rocq`) invokes `vehicle validate --cache=...` at proof-checking
  time and closes the goal only if validation succeeds. Mirrors the
  Agda `checkSpecification` macro.

* Cache paths supplied via `--cache` are canonicalised to absolute paths
  before being embedded in the generated `.v` so `rocq compile` works
  from any working directory.

* `vehicle-rocq` switched to a Dune-based build; the OCaml plugin lives
  in `vehicle-rocq/plugin/`.

### Loss backend

* `--declaration` now accepts non-property declarations and restricts output to exactly the names listed.

* Added the ability to declare custom Differentiable Logics internally in Vehicle (see documentation for details).

* Fixed a bug where the compiler was erroring on some uses of `forall` for indices.

* Fixed a bug where networks were recursively unblocked without changes. Backends now control when recursive unblocking happens.

* Fixed the differentiable logic `DL2Loss` to use `infinity` instead of `100000` for the translation of `false`.

### Python bindings

There has been a major refactoring of the Python bindings to improve usability. The following are all breaking changes.

* All methods that call the Vehicle compiler now throw either a structured `VehicleUserError` or an unstructured `VehicleInternalError`.

* Removed the unused `VehiclePropertyNotFound`, `VehicleBuiltinUnsupported`, and `VehiclePropertyNotCallable` error types.

* The method `verify` from `vehicle_lang` now i) takes an extra argument `verifier_args`, ii) the `verifier` argument has changed from the `Verifier` class to a simple string, iii) the return type has been changed from a string to a list of structured `ProgressEvent` objects.

* The method `list` from `vehicle_lang` has been renamed to `list_entities` and now returns structured Python objects instead of a JSON string.

* The method `typecheck` from `vehicle_lang` now does not accept a `TypeSystem` parameter and now returns an `Optional[VehicleUserError]` instead of a JSON string.

* A new method `vehicle_lang.typecheck_with_typesystem` has been added which accepts a secondary type system parameter `SecondaryTypeSystem` that supports the functionality removed from the `typecheck`.

## v0.24.1

### General

* Removed support for GHC 8.10 and 9.0 and added support for GHC 9.10 and 9.12.

### Loss backend

* Fixed a bug where the compiler would loop infinitely on certain specifications.

* Fixed a bug where the compiler where if a propery involved multiple quantifiers, the compiler woudl sometimes report that one of them was unbounded.

* Fixed a bug where bounds on sub-indices of a tensor weren't being detected properly.

### Solver backend

* Fixed a bug where sometiems compilation of `forall` over indices failed.

## v0.24

### Loss backend

* Transformed case where quantifier body consists of only bounds on the quantified variable from an error to a warning.

### ITP backends

* Added Isabelle and Imandra ITP backends.

* All backends: Tensor stack operations are now evaluated to tensor literals where possible.

* Rocq backend: Updated to work with the most recent version of mathcomp (2.5.0).

* Rocq backend: Fixed issues with operator precedence in generated code.

* Rocq backend: Added support for using Rocq's constructive reals instead of MathComp interfaces. This can be invoked using the `-r` or `--constructive-reals` command-line arguments when using `compile itp` or `export` with the arugment `-t Rocq`.

## v0.23

### Command-line interface

* The `vehicle compile` command has been split into three separate modes:
  - `vehicle compile loss`
  - `vehicle compile queries`
  - `vehicle compile itp`
  The three new modes have the same options as before with the sole exception that the
  `vehicle compile queries` mode has a `--format` option to replace the old `--target option`.
  This command is only used internally and therefore this is not considered a breaking change.

* The `vehicle check` command has been renamed `vehicle typecheck`.

### Verifier backend

* Missing bounds on network inputs is now a hard error rather than a warning.
  This shouldn't break anything as Marabou throws an error if there are missing bounds.

* Improved error messages when missing bounds on network inputs.

* Improved layout of the generated Marabou and VNNLIB query files so input bounds are all located in one place.

* Decreased the size of the generated Marabou and VNNLIB query files (usually by ~50%) by eliminating some redundant inequalities.

* Fixed bug where unable to compile trivial inequalities (e.g. `3 < 4`, `x < x`)

### Loss backend

* Renabled support for compilation of some specificatons to loss functions. Support will continue to grow in future releases.

* Added a PyTorch backend.

### Python bindings

* Dropped Python 3.9 support now that it has reached end-of-life upstream.

* The module `vehicle_lang.check` has been renamed `vehicle_lang.typecheck` and the
  function it contains has been renamed from `check` to `typecheck`.

## v0.22

### Verifier backend

* Improved error messages when trying to verify very dependently-typed properties.

### Python backend

* Fixes the `--json` flag parsing error when using the `verify` command.

### Command-line interface

* The `vehicle-check` command no longer errors when you request a typing subsystem.

* The `vehicle check` command now accepts the `--declaration` argument to only type-check certain declarations.

* The `vehicle list` command now accepts `network`, `dataset` and `parameter` arguments, similar to `vehicle compile` and `vehicle verify`.
They are not compulsory to pass in, but a more accurate description of the set of properties will be returned if they are.

### Other

* Fixed bug introduced in v0.21 where obsolete `.vclo` object files were incorrectly read in causing unexpected behaviour.

## Version 0.21.0

### Command-line interface

* (BREAKING) The subcommands `properties` and `resources` for `vehicle list` have been removed. The `vehicle list` command now outputs all resources as well as quantified variables as JSON.

### Python backend

* (BREAKING) Removed `vehicle_lang.list_resources` and `vehicle_lang.list_properties`, in favour of the `vehicle_lang.list` function.

* The `verify` command now produces output as JSON.

## Version 0.20.0

### Verifier backend

* Reduced compilation time from O(n^2) to O(1) where n is the size of the input tensor in certain
  cases where different sub-tensors are normalised in different ways (e.g. multi-channel images).

### Rocq backend

* Changes to syntax of compiled Rocq scripts to match standard formatting

* (BREAKING) Changes to tensor definition in the `vehicle-rocq` library

* `windController` example updated to use new tensor definition

### Command-line interface

* Fixed the `list resources` such that inferable parameters are not listed.

* Fixed parsing of the `--typeSystem` option to the `check` command.

### Python interface

* Renamed `vehicle_lang.compile_to_query` to `vehicle_lang.compile` and made the `output_file` argument non-optional.

* Added new function `vehicle_lang.compile_to_queries`.

## Version 0.19.0

### Command-line interface

* Added extra option `--loggingPass` which allows you to restrict which compiler pass
  logging is enabled for. See `vehicle --help` for more information.

* Updated the `--json` option flag to be a global command line object. When passed it will cause Vehicle to produce output as machine-readable JSON. It is currently implemented in the commands: `check`, `list`, `validate`, and `compile`.

### Verifier backend

* Fixed various bugs that sometimes occured when compiling tensors with dimensions >= 2.

* Fixed bug where comparisons between tensors sometimes caused an error.

## Version 0.18.0

### Vehicle language

* Added records to the Vehicle language. To declare a new record type:
  ```
  record Values where
    { speed : Real
    , angle : Real
    }
  ```
  and to create a new object:
  ```
  initial : Values
  initial =
    { speed = 0.5
    , angle = 180
    }
  ```
  and to access fields from that object:
  ```
  startingSpeed : Real
  startingSpeed = initial.speed
  ```
  NOTE: currently records _cannot_ currently be used as tensors. This is on our roadmap.

* When mispelling variables, the out-of-scope error message now provides a list of suggestions.

* Fixed a bug where ill-typed terms were not correctly type-checked.

### Verifier backend

* Backend now unifies syntactically distinct but semantically identical network applications,
  e.g. previously `exists x . 0.2 <= f [x + 2] and f [2 + x] >= 0.3` was compiled to a query with two network
  applications, but is now compiled to a query with a single network application.

* Improved error messages when detecting unsupported multiple network applications so that the actual values the network being applied to are printed.

* Fixed a bug with compilation of networks which have a zero dimension.

## Version 0.17.0

### The Vehicle language

* (BREAKING) The `Rat` type has been changed to `Real` to better match the upcoming v2.0 of the VNNLib specification.

To better match with the semantics of machine learning frameworks,
the `Tensor` type is no longer simply a synonym for nested `Vector`s,
e.g. `Tensor Real [1,2]` is no longer the same as `Vector (Vector Real 2) 1`.

Some breaking consequences of this are as follows:

* (BREAKING) `Tensor`s can only store the primitive types of data `Bool` and `Real`, e.g.
you can no longer write `Tensor (Nat -> Nat) [1]`.

* (BREAKING) All `@network` declarations must use `Tensor` types rather than `Vector` types (`@dataset` declarations
can still use a mixture of either).

* (BREAKING) `forall _ in _` no longer works for `Tensor`/`Vector` types.

Some positive changes from this:

* Comparison operators `<`, `>`, `<=`, `>=`, `==` and `!=` can now be used over tensors, and have type
`Tensor Real ds -> Tensor Real ds -> Bool`.

* Added new pointwise comparison operators `.<`, `.>`, `.<=`, `.>=`, `.==` and `.!=` which have type
`Tensor Real ds -> Tensor Real ds -> Tensor Bool ds`.

* Added new reduction operators over tensors:
  ```
  reduceAnd : Tensor Bool ds -> Bool -> Bool
  reduceOr : Tensor Bool ds -> Bool -> Bool
  reduceSum : Tensor Real ds -> Real -> Real
  reduceMul : Tensor Real ds -> Real -> Real
  reduceMin : Tensor Real ds -> Real -> Real
  reduceMax : Tensor Real ds -> Real -> Real
  ```

* Pointwise `min` and `max` now work over `Tensor`s.

* Improved compilation of `min` and `max` so that in some cases they generate exponentially less queries.

### Command-line interface

* A new command `list` with sub-commands `resources` and `properties`, to list resources and properties in a vehicle specification.

* Added a new option `--json` to the `vehicle validate` command that causes Vehicle to output the result of the check as machine-readable JSON.

### Python interface

* Exposed the other modes' functionality in Python in the `vehicle_lang` module as:
  - `check`
  - `compile_to_query`
  - `validate` which outputs as JSON
  - `export_to_solver`
  - `list_resources` and `list_properties` which output as JSON

### Agda interface

* (BREAKING) Upgraded dependency on Agda standard library from v2.0 to v2.2

### Rocq interface

New Rocq backend for Vehicle, allowing specifications to be compiled to Rocq proof scripts.

* Added Rocq as an export target, e.g. `vehicle export --target Rocq`

* Added `vehicle-rocq` library to contain supporting definitions for compiled scripts

* Updated `windController` example to demonstrate Rocq backend

### Other

* Fixed bug where `type` declarations with parameters were handled incorrectly.

* Fixed bug where `let .. in ..` statements weren't typed checked correctly.

* Fixed bug in Agda compilation where decidable `Bool`s were incorrectly translated to types.

* Better error messages for typing errors

## Version 0.16.1

* Fixed detection of Marabou timeouts.

## Version 0.16

* Decreased type-checking time by ~50%

* Decreased the size of generated verification plan files by 75%

* Improved the ordering of constraints in generated query files.

* Added better handling of verifier timeouts.

* If a verifier throws an error whilst verifying a property, Vehicle will now continue to try
  verify the other properties in the file instead of immediately exiting.

* When multiple similar warnings are thrown at different indices of the same property vector (i.e. properties of type `Vector Bool n`), they are now collapsed into a single warning.

* When Vehicle has finished verifying a vector of properties, Vehicle will now output the stats about the number verified, falsified, timed-out and errored.

* Added command-line option `--no-warnings` which prevents Vehicle from printing warnings

* Added command-line option `--no-sat-print` to `vehicle verify` mode which prevents Vehicle from printing witnesses and counter-examples found during verification.

## Version 0.15

* Added functions `min` and `max` over rationals.

## Version 0.14.1

* Removed `Explicit` as a command line compilation target option as it never worked.

* Fixed bug where generated Agda files sometimes incorrectly said `Unable to read the verification cache from file`.

## Version 0.14.0

* Fixed spurious "Unnecessary resources provided" warning when exporting to ITPs.

* Drastically reduced memory consumption when compiling verification queries.

* Removed `Int` from the VCL language as not currently needed.

## Version 0.13.0

* Allow `@parameter`s to be used as network sizes.

* More powerful index solver: `i` is now a valid index for vectors of size `n + 1 + i`.

* Fixed compilation bugs when using network outputs as inputs to higher order functions.

* More accurate error messages when the verifier is killed during verification.

* If during verification the verifier throws an error, Vehicle will now create a reproducer
  automatically.

* Added new command-line option `--verifier-args` to `verify` mode that allows extra
  arguments to be passed directly to the verifier.

* Fixed bug when reconstructing witnesses using Fourier-Motzkin elimination.

## Version 0.11.1

* Fixed bug properties involving the comparison of abstract `Index` values would throw
  a `Something went wrong in query compilation` error.

* Added warnings to `compile` command when you hit Marabou bug
  https://github.com/NeuralNetworkVerification/Marabou/issues/670

* Added warnings to `compile` command when not all input variables are well-constrained.

## Version 0.11.0

* In order to better follow the kebab-case conventions for command line arguments
  the following command-line arguments have been renamed as follows:
    - `outputFile` -> `output`
    - `moduleName` -> `module-name`
    - `verifierLocation` -> `verifier-location`

* Fixed bug where using `forall ... in` and `exists ... in` would sometimes throw
 `unification of lambdas not implemented` error.

* When compiling a non-linear specification to verify queries, fixed the following bugs
  with the non-linearity analysis:
  - The presence of type-synonyms would cause the analysis to error.
  - Using a linear quantity as the denominator of a division would sometimes cause the analysis to error.
  - Using a linear quantity as the denominator of a division would sometimes display an erroneous error referencing a non-existent multiplication.

* Added warnings to `compile` command when unneeded resources are passed.

* Added warnings to `verify` command when properties are found to be trivial
  (i.e. there was no need to call a verifier).

* Added warnings to `verify` command when properties require the mildly unsound
  conversion of strict to non-strict inequalities.

## Version 0.10.0

* Fixed bug in display of progress bar when verification counter-example found.

* Fixed bug where `forall ... in` and `exists ... in` didn't evaluate properly during verification
  (introduced in v0.9.0).

* Improved precision of constants in the verifier queries generated.

## Version 0.9.0

* Removed the notion of a distinct notion of a "proof cache".
  Instead, the folder of verification queries generated by Vehicle serves as the proof cache.
  As part of this, the `--proofCache` argument for the command-line modes `export` and `verify`
  has been renamed `--cache`.

* After performing verification, Vehicle now writes out the witnesses and counter-examples found
  by the verifier to `.idx` format files within the verification cache.

* Exposed `verify` mode functionality in Python via the `verify` function in the `vehicle_lang`
  module (however, counter-examples are not yet provided.)

* Loss functions no longer generated via the `to_python` function from `vehicle_lang.compile`
  module, but instead can be created via the `load_loss_function` function from the
  `vehicle_lang` file.

* Fixed bug where Vehicle would run out of memory when compiling a specification with many
  individual sub-properties (e.g. robustness).

* Fixed bug in `verify` mode where disjunctions in properties without top-level quantifiers
  were being incorrectly translated.

* Fixed bug in `verify` mode where incorrect equations were generated if quantified variables
  had non-unit coefficients when expressed in terms of network inputs.

## Version 0.8.0

* Fix various bugs in the loss function backend.

* Expose `LOSS_VEHICLE` logic in the tensorflow loss function bindings.

* When calling loss functions, no longer need to have individual `()` call
  for each argument. Instead can use named arguments, e.g. for mnist spec:
  ```python
  lossFn(
        n=1,
        classifier=classifier,
        epsilon=0.001,
        trainingImages=(ZEROES_28X28,),
        trainingLabels=(0,),
  )
  ```

## Version 0.7.0

* Undocumented release of tensorflow loss function bindings.

## Version 0.6.0

* Shadowing of declaration names by local variables is no longer allowed.

* Added JSON backend target to command-line interface

* Fixed bug when compiling to verification queries where `if` statements that when lifted reduced to trivial assertions were causing a crash.

* Fixed bug when compiling to verification queries where the error "Could not eliminate variable X" was occasionally thrown.

## Version 0.5.1

* Fixed bug where reconstructing counter-examples from Marabou would sometimes crash.

* Improved command-line output from the `vehicle verify` command.

* Added warnings when quantified variables aren't related by equalities to network input and outputs.

## Version 0.5.0

* Asymptotically significant speedup when compiling specifications with very large
  tensors in them and a corresponding reduction in size of the `.vcl-plan` files being generated.

## Version 0.4.1

* Fixed bug where disjunctions were being evaluated incorrectly.

## Version 0.4.0

### Command-line changes

* The `compileAndVerify` command has been merged into the `verify` command.
  If the `specification` argument for the `verify` command is a folder containing a `.vclp` file then the behaviour remains identical to the `verify` command of the previous version.
  If it points to `.vcl` file then the behaviour is that of the removed `compileAndVerify` command.

* The names of the loss function values for the `verify` command's `target` argument have changed from the format `LossFunction-X` to the format `XLoss`, e.g. `LossFunction-Godel` to `GodelLoss`.

### Bug fixes

* Fixed bug where `vehicle compile --help` gave the wrong list of available values for the `target` argument.

* Fixed bug where sometimes using literal numbers on one side of an inequality would fail to type-check (e.g. `forall (i : Index 5) . i <= 1`).

* Fixed issue where compiling an expression with an `if` in to Marabou would fail if one of the branches was trivial.

### Errors

* Improved informativeness of error messages thrown when attempting to verify properties with multiple network applications.

* Improved error reporting when Marabou is automatically terminated by the OS (e.g. runs out of memory)

## Version 0.3.0

### General enhancements

* The verification plan files generated by `vehicle compile -t MarabouQueries` command have been
  changed from `verificationPlan.vcle` to the more readable `.vcl-plan`.

* The proof cache files generated by `vehicle verify` command have been
  changed from `X.vclp` to the more readable `.vcl-cache`.

### Command-line interface changes

* The command `vehicle verify` now requires you to point at the folder generated by the previous
  `vehicle compile` command, rather than the verification plan file within it, and therefore the
  parameter `--verificationPlan` has been changed to `--queryFolder`.

  i.e. an old command `vehicle verify --verificationPlan=my/project/queries/verificationPlan.vcle` now
  becomes `vehicle verify --queryFolder=my/project/queries`.

### Language changes

* Added additional overload for division operator `/`. Dividing two `Nat`s together now results in
  a `Rat`.

### Bug fixes

* Fixed erroneous error message generated when giving inferable parameters an unsupported type.

* Fixed erroneous evaluation of when dividing two rationals together.

* Fixed bug where the compiler would sometimes hang when reading `.vclo` files created with an
  older version of Vehicle.

## Version 0.2.0

### General enhancements

* Added support for building Vehicle with GHC 8.10, 9.2 and 9.4.

* Vehicle now generates interface files with the `.vclo` extension that cache
  the results of type-checking. If the interface file exists and the hash matches
  then it won't re-type check the original file.

* Drastically improved the performance of type-checking (e.g. AcasXu down from 20 seconds to 0.5 seconds).

* Drastically improved the performance of compilation to Marabou (e.g. mnist-robustness now takes 1.5 seconds per image as opposed to ~50 years!).

* Logs now print out in real-time instead of at the end of compilation.

* Improved error messages which involve type declarations. The messages now display
  both the original and the expanded form of the type.

* After verification, witnesses returned by the verifier are now translated and printed out.

### Command-line interface changes

* Decoupled the compilation and verification of verifier queries in the command-line
  interface.
  The `compile` command will now generate a `verificationPlan` file that stores
  all the state needed to reconstruct the truth value of the original property from the query results.
  The `verify` command now has been altered to now take in the `verificationPlan` file and
  run it.
  The old behaviour of the `verify` command which performed both compilation
  and verification has been retained in the new `compileAndVerify` command.

* The existing `check` command has been renamed `validate`.

* The new `check` command now type-checks the specification.

* The verify command now prints out progress to the command line.

* Removed the `--redirect-output` and `--redirect-error` command line options from all modes.
  This functionality can be replicated via pipes.

### Language changes

* Added `Type` to the frontend language for the type of types.

### Bug fixes

* Fixed parsing error where unbound type arguments were being generalised over in the
  opposite order that they occur.

* Fixed parsing error when partially applying `map` or `fold`.

* Fixed typing error for `map`.

* Fixed typing error for higher-order function arguments without explicit annotations.

* Fixed typing error for let-bound expressions at the top-level scope of a declaration.

* Fixed problem with properties with no infinite quantifiers getting incorrectly
  negated when compiling to Marabou queries.

* Fixed problem where properties with `forall .. in` and ``exists .. in` were
  causing compilation to Marabou to get stuck.


## Version 0.1.0

Initial alpha release for testing.
