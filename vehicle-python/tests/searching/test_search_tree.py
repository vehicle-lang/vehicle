"""Tests the decoding of the boolean trees that the search backend outputs."""

from pathlib import Path

import vehicle_lang.common as vcl_common
from vehicle_lang.backend.abstract import loss_compile_options
from vehicle_lang.common.compiler._haskell.data import (
    Conjunct,
    ConjunctAll,
    DisjunctAll,
    NonTrivial,
    Query,
    QuerySet,
    Trivial,
)
from vehicle_lang.common.compiler._haskell.program import (
    Program,
    SearchMain,
    SearchQuery,
    SearchUserVariable,
    TensorDomain,
)
from vehicle_lang.common.compiler._haskell.verification import (
    MultiProperty,
    PropertyAddress,
    QueryAddress,
    SingleProperty,
)
from vehicle_lang.common.compiler.bindings import session


def compile_search(specification: Path) -> Program:
    """Compiles a specification for search, printing the program."""
    options = loss_compile_options(
        specification, vcl_common.DL2DifferentiableLogic(), parameters={}
    )
    out = session.execute_command(["--json", "compile", "search", *options])
    assert out is not None
    return Program.from_json(out)


SPECIFICATION = """
network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = (forall x . -1 <= x <= 1 => f [x] ! 0 >= 0)
    and (exists y . 0 <= y <= 1 and f [y] ! 0 >= 1)

property t:
  type = Bool
  definition = forall (i : Index 2) . i >= 0
"""


def test_search_trees(tmp_path: Path) -> None:
    specification = tmp_path / "spec.vcl"
    specification.write_text(SPECIFICATION)
    program = compile_search(specification)
    assert isinstance(program, SearchMain)
    trees = {}
    for name, tree in program.trees:
        assert isinstance(tree, SingleProperty)
        assert tree.property.address == PropertyAddress(name, ())
        trees[name] = tree.property.booleanExpression

    def query(number: int, variable: str) -> SearchQuery:
        address = QueryAddress(number, PropertyAddress("p", ()))
        variables = (SearchUserVariable(variable, "Real", TensorDomain()),)
        return SearchQuery(address, f"p_{number - 1}", variables)

    # The `forall` is compiled to a negated query set that looks for a
    # counterexample, and the `exists` to one that looks for a witness. Each
    # query has its address, numbered from 1, and the variables that it
    # searches for.
    assert trees["p"] == NonTrivial(
        Conjunct(
            ConjunctAll(
                (
                    Query(QuerySet(True, DisjunctAll((query(1, "x"),)))),
                    Query(QuerySet(False, DisjunctAll((query(2, "y"),)))),
                )
            )
        )
    )

    # A property decided during compilation.
    assert trees["t"] == Trivial(True)


FOREACH_SPECIFICATION = """
network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

bounds : Vector Real 2
bounds = [0.5, 5]

property p:
  type = Vector Bool 2
  definition = foreach i . exists x . 0 <= x <= 1 and f [x] ! 0 >= bounds ! i
"""


def test_search_trees_foreach(tmp_path: Path) -> None:
    """
    Tests that a property declared with `foreach` has a tree for each of its
    elements, whose searches are named after the element.
    """
    specification = tmp_path / "spec.vcl"
    specification.write_text(FOREACH_SPECIFICATION)
    program = compile_search(specification)
    assert isinstance(program, SearchMain)
    [(name, tree)] = program.trees
    assert name == "p"
    assert isinstance(tree, MultiProperty)
    for index, element in enumerate(tree.properties):
        assert isinstance(element, SingleProperty)
        address = PropertyAddress("p", (index,))
        assert element.property.address == address
        variables = (SearchUserVariable("x", "Real", TensorDomain()),)
        query = SearchQuery(QueryAddress(1, address), f"p-{index}_0", variables)
        assert element.property.booleanExpression == NonTrivial(
            Query(QuerySet(False, DisjunctAll((query,))))
        )
