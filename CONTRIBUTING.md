# Table of contents

- [Getting started](#getting-started)
  - [Installing Vehicle](#installing-vehicle)
  - [Building Vehicle](#building-vehicle)
    - [Getting the source](#getting-the-source)
    - [Repository layout](#repository-layout)
    - [Building the Vehicle compiler](#building-the-vehicle-compiler)
      - [Dependencies](#dependencies)
      - [Setting up the pre-commit hooks](#setting-up-the-pre-commit-hooks)
      - [Building](#building)
      - [Testing](#testing)
      - [Debugging](#debugging)
      - [Installing the compiler from source](#installing-the-compiler-from-source)
    - [Building the Vehicle Python bindings](#building-the-vehicle-python-bindings)
      - [Dependencies](#dependencies-1)
      - [Setup](#setup)
      - [Testing](#testing-1)
      - [Building wheels and installing from source](#building-wheels-and-installing-from-source)
      - [Installing in editable mode](#installing-in-editable-mode)
  - [Editor support](#editor-support)
  - [Submitting changes](#submitting-changes)
- [Publishing a release](#publishing-a-release)

# Getting started

## Installing Vehicle

To install the latest version of Vehicle, run the following command:

```sh
pip install vehicle-lang
```

To upgrade to a newer version of Vehicle, run the following command:

```sh
pip install vehicle-lang --upgrade
```


By default, the `vehicle-lang` package keeps deep-learning frameworks behind optional extras, so you only install the ones you need:

```sh
pip install "vehicle-lang[pytorch]"
pip install "vehicle-lang[tensorflow]"
```

To install several extras at once, separate them with commas, _e.g._, `pip install "vehicle-lang[pytorch,tensorflow]"`.

### Supported platforms

Vehicle can be installed with `pip` on the following platforms and versions of Python. Each cell lists the training frameworks that are available for that combination:

| Platform                     | Python 3.11         | Python 3.12         | Python 3.13         | Python 3.14         |
| ---------------------------- | ------------------- | ------------------- | ------------------- | ------------------- |
| Linux (x86-64)               | PyTorch, TensorFlow | PyTorch, TensorFlow | PyTorch, TensorFlow | PyTorch, TensorFlow |
| Windows (x86-64)             | PyTorch, TensorFlow | PyTorch, TensorFlow | PyTorch, TensorFlow | PyTorch, TensorFlow |
| macOS (Apple Silicon, ARM64) | PyTorch, TensorFlow | PyTorch, TensorFlow | PyTorch, TensorFlow | PyTorch, TensorFlow |
| macOS (Intel, x86-64)        | PyTorch, TensorFlow | PyTorch, TensorFlow | No backends         | No backends         |

- Vehicle can still verify networks works without any training frameworks, assuming a suitable solver is available.
- Linux distributions must have glibc 2.28 or later. Distributions based on musl, such as Alpine, are not supported.
- Free-threaded builds of Python are not supported.

## Building Vehicle

<a id="getting-the-source"></a>

### Getting the source

The main repository is [vehicle-lang/vehicle]. It contains the Vehicle compiler, the standard library, bindings for Python, Agda, Rocq, Isabelle and Imandra, and a collection of examples and tools.

To start working on Vehicle, clone the repository:

```sh
git clone https://github.com/vehicle-lang/vehicle.git
cd vehicle
```

The default branch is `dev`. Base your work on it.

### Repository layout

The directories you are most likely to need are:

| Directory | Contents |
| --- | --- |
| `vehicle-compiler/` | The Vehicle compiler: the library (`src/`), the executable (`app/`) and the tests (`tests/`). |
| `vehicle-syntax/` | The parser and grammar of the Vehicle language. |
| `tasty-golden-executable/` | The custom framework that runs the golden tests. |
| `vehicle-python/` | The Python bindings, published to PyPI as `vehicle-lang`. |
| `vehicle-agda/`, `vehicle-rocq/`, `vehicle-isabelle/`, `vehicle-imandra/` | Support libraries for the interactive theorem prover backends. |
| `docs/` | The user documentation, built with Sphinx. Some pages include sections of this file. |
| `examples/` | Example specifications. |
| `scripts/` | Helper scripts for formatting, profiling and benchmarking. |

### Building the Vehicle compiler

#### Dependencies

To build the Vehicle compiler you need the Haskell compiler, [GHC], and the Haskell package manager, [Cabal]. CI currently tests the compiler with GHC versions from 9.4.8 up to 9.14.1. The exact versions are listed in [build-vehicle-compiler.yml].

We recommend that you install [our preferred version of GHC](#the-preferred-version-of-ghc).

<a id="installing-ghc-and-cabal"></a>

##### Installing GHC and Cabal

We recommend that you install GHC and Cabal using [GHCup].

1. Install GHCup by following the instructions on its website: <https://www.haskell.org/ghcup/>

2. Install GHC 9.4.8 and Cabal.

   Run the following commands:

   ```sh
   ghcup upgrade
   ghcup install ghc 9.4.8
   ghcup set ghc 9.4.8
   ghcup install cabal 3.10.2.1
   ghcup set cabal 3.10.2.1
   ```

3. Check that the installation worked.

   Run the following command:

   ```sh
   ghc --version
   ```

   This should print:

   ```
   The Glorious Glasgow Haskell Compilation System, version 9.4.8
   ```

   Run the following command:

   ```sh
   cabal --version
   ```

   This should print:

   ```
   cabal-install version 3.10.2.1
   compiled using version 3.10.2.1 of the Cabal library
   ```

You can use a different version of GHC from the range that CI tests. However, building the Python bindings _requires_ [our preferred version](#the-preferred-version-of-ghc).

##### The preferred version of GHC

The preferred version of GHC is currently _GHC 9.4.8_. We recommend that you use it, and the Python bindings require it.

#### Setting up the pre-commit hooks

The Vehicle repository uses [pre-commit] to run formatters and linters before each commit. The hooks need [pre-commit], [cabal-fmt] and [ormolu]. CI checks formatting with ormolu 0.7.1.0, so install that exact version, or CI may disagree with your local formatting.

We recommend that you install these hooks.

1. Ensure that you have installed GHC and Cabal.

2. Install pre-commit by following the instructions on its website: <https://pre-commit.com/#install>

3. Install cabal-fmt.

   Run the following command:

   ```sh
   cabal install cabal-fmt --ignore-project --overwrite-policy=always
   ```

4. Install ormolu.

   Run the following command:

   ```sh
   cabal install ormolu-0.7.1.0 --ignore-project --overwrite-policy=always
   ```

   Ensure that the directory where Cabal installs executables (usually `~/.local/bin` or `~/.cabal/bin`) is on your `PATH`.

5. From the root of your local copy of the Vehicle repository, install the pre-commit hooks:

   ```sh
   pre-commit install
   ```

   This should print:

   ```
   pre-commit installed at .git/hooks/pre-commit
   ```

   You need to run this command again in every fresh clone of the repository.

6. Test the pre-commit hooks.

   Run the following command:

   ```sh
   pre-commit run --all-files
   ```

The hooks run every time you run `git commit`. If a hook fails, it has often already fixed the problem: review its changes, stage them, and commit again. CI checks every file, not just the ones you changed, so `pre-commit run --all-files` is the best way to reproduce a CI failure locally.

To skip a single hook, set `SKIP`, _e.g._, `SKIP=ormolu git commit ...`. To skip all hooks, add the `--no-verify` flag to `git commit`.

#### Building

Ensure that you have the source code and that you have installed GHC and Cabal.

1. Update the list of Haskell packages.

   Run the following command:

   ```sh
   cabal update
   ```

2. From the root of your local copy of the Vehicle repository, build the Vehicle compiler:

   ```sh
   cabal build vehicle:exe:vehicle
   ```

   The first build downloads and compiles all of Vehicle's dependencies, so it can take a while.

To run the compiler you just built without installing it, use `cabal run`, _e.g._:

```sh
cabal run vehicle:exe:vehicle -- --help
```

<a id="testing"></a>

#### Testing

Ensure that you can build the Vehicle compiler.

The tests for the Vehicle compiler are in the `vehicle-compiler/tests/` directory. They use [the Tasty testing framework], and the golden tests also use the custom driver in `tasty-golden-executable/`.

There are three test suites for the Vehicle compiler:

- [The unit tests](#the-unit-tests) (`unit-tests`)
- [The golden tests](#the-golden-tests) (`golden-tests`)
- [The LSP tests](#the-lsp-tests) (`lsp-tests`)

To run the two suites that CI runs, use:

```sh
cabal test unit-tests golden-tests --test-show-details=streaming --test-option=--color=always
```

This builds the Vehicle compiler if necessary and then runs the tests. The last lines of output should look like this:

```
Running 1 test suites...
Test suite unit-tests: RUNNING...
Tests
  CommandLineParser
    noMode
      redirectLogs:                  OK
      logging:                       OK

  ...

All 10 tests passed (0.00s)
Test suite unit-tests: PASS

Running 1 test suites...
Test suite golden-tests: RUNNING...
Compiler
  specifications
    windController
      TypeCheck:      OK (2.33s)
      List:           OK (1.95s)
      ...

  ...

All 503 tests passed (31.16s)
Test suite golden-tests: PASS
```

The option `--test-show-details=streaming` prints details about each test as it runs, and `--test-option=--color=always` turns on colour. Without these options the output is much shorter:

```
Running 1 test suites...
Test suite unit-tests: RUNNING...
Test suite unit-tests: PASS
Running 1 test suites...
Test suite golden-tests: RUNNING...
Test suite golden-tests: PASS
```

##### Running specific tests

To run only the tests whose name contains `X`, add `--test-option="-p /X/"`. For example, to run only the tests for the wind controller specification (`vehicle-compiler/tests/golden/specifications/windController/`), add `--test-option="-p /windController/"`:

```
Running 1 test suites...
Test suite golden-tests: RUNNING...
Compiler
  specifications
    windController
      TypeCheck:      OK (2.33s)
      List:           OK (1.95s)
      VNNLib:         OK (2.71s)
      Marabou:        OK (2.32s)
      Agda:           OK (2.52s)
      Rocq:           OK (2.61s)
      Isabelle:       OK (2.80s)
      Imandra:        OK (2.42s)
      DL2Loss:        OK (1.25s)
      Search:         OK (0.89s)

All 10 tests passed (3.21s)
Test suite golden-tests: PASS
```

To narrow this down to the tests for the Agda backend, add `--test-option="-p /windController.Agda/"` instead:

```
Running 1 test suites...
Test suite golden-tests: RUNNING...
Compiler
  specifications
    windController
      Agda: OK (0.23s)

All 1 tests passed (0.23s)
Test suite golden-tests: PASS
```

For more information on patterns, see [the Tasty documentation].

##### The unit tests

The unit tests check the internals of the compiler, _e.g._, the command-line parser.

Run the following command:

```sh
cabal test unit-tests --test-show-details=streaming --test-option=--color=always
```

These tests are written in Haskell, in `vehicle-compiler/tests/unit/`.

##### The golden tests

The golden tests check the compiler as a whole. They run it on input files and compare its output with expected output stored in golden files, which have the `.golden` file extension.

Run the following command:

```sh
cabal test golden-tests --test-show-details=streaming --test-option=--color=always
```

The tests live in `vehicle-compiler/tests/golden/`, sorted into the categories `errors`, `features`, `issues`, `specifications` and `warnings`. Each test directory contains a `test.json` file. The following is an extract from `vehicle-compiler/tests/golden/specifications/windController/test.json`:

```json
[
  {
    "name": "TypeCheck",
    "run": "vehicle typecheck -s spec.vcl",
    "needs": ["spec.vcl"]
  },
  {
    "name": "Marabou",
    "run": "vehicle compile queries -s spec.vcl -f MarabouQueries -o Marabou.queries/ --network controller:controller.onnx",
    "needs": ["spec.vcl", "controller.onnx"],
    "produces": ["Marabou.queries/*.txt", "Marabou.queries/*.vcl-plan"],
    "ignore": {
      "lines": ".*\"fileHash\".*"
    },
    "sizeOnly": ".vcl-plan"
  },
  {
    "name": "Rocq",
    "run": "vehicle compile itp -s spec.vcl -t Rocq -o Rocq.v",
    "needs": ["spec.vcl"],
    "produces": ["Rocq.v"]
  }
]
```

Each `test.json` file contains a list of test cases. Each test case must have the following fields:

- `name`: The name of the test case.
- `run`: The command to run.

A test case can also have the following optional fields:

- `needs`: A list of input files that the command needs.
- `produces`: A list of output files that the command produces. Glob patterns are allowed.
- `external`: A list of external programs that the command needs. See below.
- `enabled`: Whether the test case is enabled.
- `ignore`: Settings for the diff algorithm:
  - `lines`: A regular expression matching lines that the diff should ignore.
  - `files`: A list of output files that the diff should ignore.
- `sizeOnly`: A file extension, _e.g._, `.vcl-plan`. For files with this extension, the test only reports changes in size, not the full diff. This is useful for very large files where a full diff is not informative.
- `timeout`: A time after which the test case fails. Write it as a number with the suffix `ms` (milliseconds), `s` (seconds), `m` (minutes) or `h` (hours).

The standard output of the command is compared with `<name>.out.golden`, if that file exists. Each file listed in `produces` is compared with the file of the same name with `.golden` appended.

Test cases that list an `external` program are skipped by default. To run them, add `--test-option="--allowlist-externals=<external>"` to the test command, where `<external>` is the name of the program, _e.g._, `rocq`.

##### Checking the theorem prover golden files

The golden tests check that the files generated for the interactive theorem provers (Agda, Rocq and Isabelle) match their golden files. A test folder can also contain an `itp-tests.json` file, which describes checks that the theorem provers accept those golden files. These checks do not need Vehicle, only the theorem prover and its Vehicle library (`vehicle-agda`, `vehicle-rocq` or `vehicle-isabelle`). For example, `vehicle-compiler/tests/golden/specifications/windController/itp-tests.json` contains:

```json
[
  {"prover": "agda"},
  {"prover": "rocq"},
  {"prover": "isabelle"}
]
```

Each check has a `prover` field (`agda`, `rocq` or `isabelle`), and passes if that prover accepts the golden file generated for it, _i.e._, `Agda.agda.golden`, `Rocq.v.golden` or `isabelle/Isabelle.thy.golden`. The command run for each prover is in `scripts/check-itp-goldens`. A check can also have the following optional fields:

- `file`: The file to check, if not the default one for the prover. It is copied from the golden file of the same name with `.golden` appended.
- `session`: For Isabelle, the session to build, defined in `isabelle/ROOT` in the test folder. Defaults to `IsabelleTest`.
- `name`: A name for the check, shown in the output.
- `expect`: `failure` if the prover should reject the file rather than accept it.
- `expect-output`: Text that the output of the prover must contain.
- `cache`: For files generated with a verification cache, whose proofs run `vehicle validate`. See below.
- `enabled`: Whether the check is enabled.

The Agda and Rocq libraries check the proofs in files generated with a verification cache by running `vehicle validate --cache=<folder>`, which passes if its output contains `Status: verified`. To test this without Vehicle, such checks run the theorem prover with a mock `vehicle`, `scripts/mock-vehicle/vehicle`, which prints a given output. Its outputs are golden files that a Python test, `test_itp_outputs` in `vehicle-python/tests/validation/test_validate.py`, checks are the output of the real `vehicle validate`, so the two cannot drift apart. For example, `vehicle-compiler/tests/golden/specifications/andGate/itp-tests.json` contains:

```json
{
  "prover": "agda",
  "name": "unverified cache",
  "file": "AgdaCache.agda",
  "cache": {
    "folder": "Marabou.queries",
    "validate-output": "ValidateUnverified.out"
  },
  "expect": "failure",
  "expect-output": "Status: unverified"
}
```

Here `AgdaCache.agda.golden` is the golden file of the `AgdaCache` test in the `test.json` of the same folder, and `ValidateUnverified.out.golden` is the output of `vehicle validate` for the prepared cache in `Unverified.queries`, as checked by `test_itp_outputs`. The check creates the cache folder containing the output, points the path of the cache in the copied file at it, and puts the mock first on the `PATH`. Agda only runs executables listed in `$AGDA_DIR/executables`, so for Agda the absolute path of the mock must be listed there.

To run the checks for a theorem prover, run the following command from the root of the repository:

```sh
scripts/check-itp-goldens rocq
```

Add `-p <pattern>` to only run the checks for the test folders whose path contains `<pattern>`, _e.g._, `-p windController`.

To display only the change in size for a file type in every test, add `--test-option="--sizeOnly=<extension>"` to the test command.

To change the logging level of the compiler during the golden tests, add `--test-option="--vehicle-logging=<level>"`, where `<level>` is one of `NoDetail`, `MinDetail`, `MidDetail` or `MaxDetail`. Logging changes the output of the compiler, so the golden tests will fail while it is turned on. Use it only to debug a failing test.

##### Adding golden tests

1. Create a new directory under the appropriate category in `vehicle-compiler/tests/golden/`, _e.g._, `vehicle-compiler/tests/golden/issues/myIssue/`.
2. Add the input files, _e.g._, `spec.vcl`, and a `test.json` file that describes the test cases.
3. Generate the golden files by running the new tests with `--accept`, as described in [Updating the golden files](#updating-the-golden-files), _e.g._:
   ```sh
   cabal test golden-tests --test-option="-p /myIssue/" --test-option="--accept"
   ```
4. Check that the generated `.golden` files contain the output you expect, and commit them with the test.

##### Updating the golden files

If you change the output of the Vehicle compiler, you need to update the golden files in `vehicle-compiler/tests/golden/`.

**Warning**: The following procedure overwrites the golden files. If you accept wrong output, the tests will check for that wrong output from then on.

The option `--test-option="--accept"` replaces the golden files with the current output of the compiler. The procedure for updating the golden files is:

1. Ensure that all your changes are committed, so that you can see what `--accept` changes.
2. Run the following command:
   ```sh
   cabal test golden-tests --test-option="--accept"
   ```
3. Review the changes to the golden files, _e.g._, with:
   ```sh
   git diff
   ```
4. Check that every change is one you intended. If any are not, discard them with `git restore <path>` and fix the compiler instead.

##### The LSP tests

The LSP tests use `lsp-test` to run end-to-end sessions with the language server (`vehicle lsp`).

Run the following command:

```sh
cabal test lsp-tests --test-show-details=streaming --test-option=--color=always
```

These tests are written in Haskell, in `vehicle-compiler/tests/LSP/`.

Note: The LSP tests are not run in CI yet, because the language server is still in early development. They will be added to CI once the language server is more stable.

##### Continuous integration

CI runs on GitHub Actions and is configured in `.github/workflows/ci.yml`:

- On pull requests, CI builds and tests the compiler and the Python bindings on Linux, using the primary GHC version only.
- In the merge queue and on release tags, CI runs the full matrix (Linux, macOS and Windows, and every supported GHC version), plus the Agda, Rocq and Isabelle integration tests.
- The integration tests do not need Vehicle. They type-check the theorem prover golden files (see [Checking the theorem prover golden files](#checking-the-theorem-prover-golden-files)).

So a pull request that passes CI can still fail in the merge queue, _e.g._, on Windows or on an older GHC version.

#### Debugging

##### Logging

To see what the compiler is doing, run it directly with logging turned on:

```sh
cabal run vehicle:exe:vehicle -- --logging=MaxDetail ...
```

This is also the best way to investigate a suspected infinite loop: the golden tests only report the output of a run that finishes, so a loop just looks like a test that never ends.

##### Extra logging

Some useful debugging information is not logged even at the highest logging level, because it is too verbose. For example, to see how expressions are normalised, enable the commented-out versions of `showEntry` and `showExit` in `Vehicle.Compile.Normalise.Force`.

##### Profiling

There are scripts for profiling the time and memory use of the Vehicle compiler:

- `./scripts/vehicle-profile-time`
- `./scripts/vehicle-profile-heap`

For instructions, see the comments at the top of these files.

#### Installing the compiler from source

Ensure that you have the source code and that you have installed GHC and Cabal.

1. Update the list of Haskell packages.

   Run the following command:

   ```sh
   cabal update
   ```

2. From the root of your local copy of the Vehicle repository, install the Vehicle compiler:

   ```sh
   cabal install vehicle:exe:vehicle --install-method=copy --overwrite-policy=always
   ```

   The last lines of the output tell you _where_ Cabal installed the Vehicle compiler. By default, this is either `~/.local/bin` or `~/.cabal/bin`. To choose a different directory, pass `--installdir`.

   Ensure that the directory where Vehicle is installed is on your `PATH`.

3. Check that the installation worked.

   Run the following command:

   ```sh
   vehicle --version
   ```

   This should print `0.30.0`.

### Building the Vehicle Python bindings

#### Dependencies

To build the Vehicle Python bindings you need:

- GHC and Cabal: specifically, [our preferred version of GHC](#the-preferred-version-of-ghc).
- [uv](https://docs.astral.sh/uv/), which manages the Python environment, the lockfile and builds (see the official [Projects guide](https://docs.astral.sh/uv/guides/projects/)).
- A supported version of CPython (3.11–3.14). Pre-release versions of Python are not guaranteed to work. We recommend pinning the interpreter with `uv python pin`, so that every sync uses the same version (see [Installing Python](https://docs.astral.sh/uv/guides/install-python/)).

##### Installing uv

Follow the official `uv` installation guide, or run one of the quick installers:

- macOS / Linux: `curl -LsSf https://astral.sh/uv/install.sh | sh`
- Windows (PowerShell): `powershell -ExecutionPolicy ByPass -c "irm https://astral.sh/uv/install.ps1 | iex"`

Check the installation with `uv --version`.

#### Setup

Ensure that you have the source code, GHC, Cabal and `uv`.

1. Go to the `vehicle-python` directory in your local copy of the Vehicle repository:

   ```sh
   cd path/to/vehicle/vehicle-python
   ```

2. Create (or refresh) the project environment:

   ```sh
   uv sync --extra pytorch
   ```

   `uv sync` reads `vehicle-python/pyproject.toml` and `uv.lock`, creates the environment in `.venv`, and installs the bindings into it. This includes building the Vehicle compiler, so the first sync takes a while.

   By default, `uv sync` also installs the `dev` dependency group, which contains the test dependencies and pre-commit. The other dependencies are deliberately few. Install the extras you need with the `--extra` flag (see [Managing dependencies](https://docs.astral.sh/uv/concepts/projects/dependencies/)):

   - `pytorch`: the PyTorch backend, which we recommend.
   - `tensorflow`: the TensorFlow backend.

   For example, `uv sync --extra pytorch --extra tensorflow` installs both backends, and `uv sync --all-extras` installs everything.

<a id="testing-1"></a>

#### Testing

Ensure that you have completed the [setup](#setup). The tests for the Python bindings are in `vehicle-python/tests/` and use [pytest]. The pytest configuration is in `vehicle-python/pyproject.toml`.

The tests are organised by feature, with the tests of a feature's public interface and of its internal modules in the same folder:

- `tests/package/`: the structure and imports of the package, the error classes, the `vehicle` executable's choice of implementation for each command, and [the Pygments syntax highlighter] integration (`test_pygments.py`).
- `tests/compiler/`: the bindings to the Haskell compiler, _i.e._, `compile`, `export`, `list`, and the errors and warnings that it reports.
- `tests/cache/`: reading verification caches and checking the integrity of their resources.
- `tests/training/`: loading specifications as loss functions and training with them.
- `tests/backend/`: the PyTorch and TensorFlow backends and their samplers.
- `tests/searching/`: searching for counterexamples and witnesses.
- `tests/verification/`: `vehicle verify`, from running a single query through a solver to the command itself.
- `tests/validation/`: `vehicle validate`.
- `tests/data/`: the specifications and networks used by the tests.
- `tests/helpers/`: helpers shared by more than one test module, _e.g._, for compiling a specification to a verification cache, and solvers whose answers the tests control. Test modules import these from here rather than from each other. A test that takes the `framework` fixture is run with each machine learning framework that is installed, through the interface in `tests/helpers/frameworks.py`, so tests of the loss backends are written once rather than once per framework.

##### Running all tests

To run every test with the pinned interpreter, run the following command from `vehicle-python`:

```sh
uv run python -m pytest
```

Add `--extra pytorch` or `--extra tensorflow` to also run the tests for those backends.

##### Running specific tests

Pass a file or directory to pytest to run only the tests in it, _e.g._:

```sh
uv run python -m pytest tests/package/test_package.py
```

Use pytest selectors such as `-k` to run only the tests whose names match, _e.g._:

```sh
uv run python -m pytest -k 'test_main'
```

For more information, see [the pytest documentation].

##### Running the tests on every supported Python version

Install the supported interpreters (you only need to do this once):

```sh
uv python install 3.11 3.12 3.13 3.14
```

Then run the tests with each of them:

```sh
for version in 3.11 3.12 3.13 3.14; do
  echo "==> pytest under Python ${version}"
  UV_PYTHON_PREFERENCE=managed \
    uv run --python "${version}" python -m pytest
done
```

In PowerShell, the equivalent loop is:

```powershell
$versions = @("3.11", "3.12", "3.13", "3.14")
foreach ($version in $versions) {
  Write-Host "==> pytest under Python $version"
  $env:UV_PYTHON_PREFERENCE = "managed"
  uv run --python $version python -m pytest
}
```

You can add pytest arguments after `python -m pytest`, and `--extra tensorflow` where TensorFlow is supported.

#### Building wheels and installing from source

Ensure that you have completed the [setup](#setup).

1. Build the Vehicle Python bindings. From `vehicle-python`, run:

   ```sh
   uv build
   ```

   This creates the directory `dist`, which contains "wheels", the binary distribution format for Python packages. The wheels have file names like `vehicle_lang-0.30.0-cp311-cp311-macosx_13_0_arm64`:

   ```sh
   #   Supported
   #   Python   _____
   #   versions      \
   #                  vvvvvvvvvvv
   vehicle_lang-0.30.0-cp311-cp311-macosx_13_0_arm64
   #                              ^^^^^^^^^^^^^^^^^
   #   Supported                /
   #   Operating System  ______/
   #   and Architecture
   ```

   On Linux, the operating system part is a [manylinux] platform tag, such as `manylinux2014` or `manylinux_2_28`. The `manylinux_2_28` tag means that the wheel works on any Linux distribution with glibc 2.28 or later. The `manylinux2014` tag is an alias for `manylinux_2_17`.

   `uv build` uses the interpreter pinned for the project, or the system default if none is pinned. To build for a different version of Python, run `uv python install <version>` and `uv python pin <version>`, then build again.

   To build and repair the wheels the way CI does (with `auditwheel` on Linux and `delocate` on macOS), use the helper script instead:

   ```sh
   uv run --group wheel scripts/build-wheel.sh
   ```

   **Warning**: Wheels built with these instructions are less portable than the wheels built by CI:

   - macOS wheels built locally require _at least_ your version of macOS.
   - Linux wheels built locally require _at least_ your system's version of glibc, whereas CI builds them in a `manylinux_2_28` container.

     You can find your system's glibc version by running:

     ```sh
     python -c 'import platform; print(platform.libc_ver())'
     ```

2. Install the wheel into the Python environment you want to use (outside the uv-managed project):

   ```sh
   python -m pip install dist/vehicle_lang-*.whl
   ```

   If `dist/` contains more than one wheel, give the full file name of the one that matches your Python version and platform.

3. Check that the Vehicle compiler was installed.

   Run the following command:

   ```sh
   vehicle --version
   ```

   This should print `0.30.0`.

4. Check that the `vehicle_lang` package was installed.

   Run the following command:

   ```sh
   python -c 'import vehicle_lang; print(vehicle_lang.__version__)'
   ```

   This should print the same version as above.

#### Installing in editable mode

When you are working on the Python bindings, you don't need a separate editable install: `uv sync` already installs the local project into `.venv` in editable mode, so changes to the Python code take effect immediately.

The Vehicle compiler inside the bindings is _not_ rebuilt automatically. When the Haskell code changes, rebuild it with:

```sh
uv sync --extra pytorch --reinstall-package vehicle_lang
```

and then run pytest as usual:

```sh
uv run python -m pytest
```

Run `uv sync` again whenever the dependencies (or the preferred GHC version) change, so that your environment matches the lockfile.

## Editor support

You can use whatever development environment you prefer.

We recommend [VSCode] with the following extensions, depending on which parts of Vehicle you intend to work on:

| Project | Language | Extension |
| --- | --- | --- |
| _any_ | Vehicle | [Vehicle Syntax Highlighting](https://marketplace.visualstudio.com/items?itemName=wenkokke.vehicle-syntax-highlighting) |
| _any_ | Haskell | [Haskell](https://marketplace.visualstudio.com/items?itemName=haskell.haskell), [Haskell Syntax Highlighting](https://marketplace.visualstudio.com/items?itemName=justusadam.language-haskell) |
| _any_ | Cabal | [cabal-fmt](https://marketplace.visualstudio.com/items?itemName=berberman.vscode-cabal-fmt) |
| _any_ | Markdown | [MyST-Markdown](https://marketplace.visualstudio.com/items?itemName=ExecutableBookProject.myst-highlight) |
| vehicle-agda | Agda | [agda-mode](https://marketplace.visualstudio.com/items?itemName=banacorn.agda-mode) |
| vehicle-rocq | Rocq | [VsCoq](https://marketplace.visualstudio.com/items?itemName=maximedenes.vscoq) |
| vehicle-python | Python | [Python](https://marketplace.visualstudio.com/items?itemName=ms-python.python), [Pylance](https://marketplace.visualstudio.com/items?itemName=ms-python.vscode-pylance), [Ruff](https://marketplace.visualstudio.com/items?itemName=charliermarsh.ruff) |
| vehicle-python | TOML | [Even Better TOML](https://marketplace.visualstudio.com/items?itemName=tamasfe.even-better-toml) |

## Submitting changes

1. Create a branch from `dev` for your change.
2. Make your change, and add or update tests for it. If your change affects the compiler's output, [update the golden files](#updating-the-golden-files).
3. If your change is visible to users, describe it under `## Next release` in `ChangeLog.md`.
4. Run the pre-commit hooks and the tests locally.
5. Open a pull request against `dev`. Once CI passes and the pull request is approved, it is merged through the merge queue, which runs the [full CI matrix](#continuous-integration).

# Publishing a release

Vehicle is released on [PyPI], the Python Package Index, and on GitHub Releases. CI builds the wheels for every supported platform and publishes them when a version tag is pushed, so you don't need to build or upload anything yourself.

To publish a release, you need permission to push tags to [vehicle-lang/vehicle], and you need [`pipx`][pipx] installed. You also need GHC, Cabal and `uv` to run the tests locally.

The procedure to create a new release is:

1. Go to your local copy of the Vehicle repository.

2. Ensure that you are on the default branch `dev`, and that it is up to date with GitHub.

3. Ensure that all changes are _committed and pushed_.

4. Ensure that the latest CI run in the merge queue passed: <https://github.com/vehicle-lang/vehicle/actions/workflows/ci.yml?query=event%3Amerge_group>

5. In `ChangeLog.md`, rename the `## Next release` heading to the new version, _e.g._, `## v1.2.0`.

6. Choose which part of the version number to increase, and preview the change:

   - For a **major** version, run:

     ```sh
     pipx run bumpver update --major --dry
     ```

   - For a **minor** version, run:

     ```sh
     pipx run bumpver update --minor --dry
     ```

   - For a **patch** version, run:

     ```sh
     pipx run bumpver update --patch --dry
     ```

   The output contains a diff of the changes that bumpver will make.

   If the diff looks right, run the same command without the `--dry` flag.

   This updates the version number everywhere, commits the change, creates a Git tag, and pushes both to GitHub.

7. Check that CI builds the wheels and publishes them to PyPI and GitHub Releases: <https://github.com/vehicle-lang/vehicle/actions/workflows/ci.yml?query=event%3Apush>

   The release will be at a URL like:

   <https://github.com/vehicle-lang/vehicle/releases/tag/v0.30.0>

[vehicle-lang/vehicle]: https://github.com/vehicle-lang/vehicle
[GHC]: https://www.haskell.org/ghc/
[Cabal]: https://www.haskell.org/cabal/
[build-vehicle-compiler.yml]: .github/workflows/build-vehicle-compiler.yml
[GHCup]: https://www.haskell.org/ghcup/
[pipx]: https://pypa.github.io/pipx/
[the Tasty testing framework]: https://hackage.haskell.org/package/tasty
[the Tasty documentation]: https://hackage.haskell.org/package/tasty#patterns
[pytest]: https://docs.pytest.org/en/latest/
[the pytest documentation]: https://docs.pytest.org/en/stable/how-to/usage.html#specifying-which-tests-to-run
[the Pygments syntax highlighter]: https://pygments.org
[PyPI]: https://pypi.org
[VSCode]: https://code.visualstudio.com/
[pre-commit]: https://pre-commit.com/
[cabal-fmt]: https://hackage.haskell.org/package/cabal-fmt
[ormolu]: https://hackage.haskell.org/package/ormolu
[manylinux]: https://github.com/pypa/manylinux#readme
