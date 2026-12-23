"""Translate Vehicle loss ASTs into executable Python."""

import ast as py
import keyword
import re
from abc import ABCMeta
from dataclasses import dataclass, field
from fractions import Fraction
from functools import reduce
from pathlib import Path
from types import CodeType
from typing import Any, Iterator, Mapping, Sequence

import black

from ...common._utils import VEHICLE_PATH
from ...common.compiler._haskell import program as vcl
from ...common.compiler._haskell.error import VehicleUserError
from ...common.compiler._haskell.provenance import MISSING
from ...common.compiler.typing import DeclarationName
from ._builtins import AnyBuiltins, Tensor
from ._samplers import ABCSampler


# Helper to raise a TypeError while compiling
def invalid_type(py_ast: py.Module | py.Expression, error: TypeError) -> TypeError:
    py_ast_str: str
    try:
        py_ast_str = py.unparse(py_ast)
    except Exception:
        py_ast_str = py.dump(py_ast)
    return TypeError(f"{error}\n{py_ast_str}")


################################################################################
### Translation from Vehicle AST to Python AST
################################################################################


class EraseType(Exception):
    pass


@dataclass(frozen=True)
class Resources:
    """
    The values of the networks, datasets and parameters of a specification,
    keyed by their names, which are given to the declarations of them
    (`DefAbstract`) in a compiled program.
    """

    networks: Mapping[DeclarationName, Any] = field(default_factory=dict)
    datasets: Mapping[DeclarationName, Any] = field(default_factory=dict)
    parameters: Mapping[DeclarationName, Any] = field(default_factory=dict)

    def value(self, declaration: vcl.DefAbstract) -> Any:
        """
        The value of the resource that the declaration declares.

        :raises VehicleUserError: if no value was provided for it.
        """
        values, argument = {
            "Network": (self.networks, "networks"),
            "Dataset": (self.datasets, "datasets"),
            "Parameter": (self.parameters, "parameters"),
        }.get(declaration.sort, ({}, None))
        if declaration.name in values:
            return values[declaration.name]
        raise VehicleUserError(
            provenance=None,
            problem=f"No value was provided for the {declaration.sort.lower()} "
            f"'{declaration.name}'",
            fix=f"provide it via `{argument}`" if argument else None,
        )


# The name of the dictionary, in the context of the generated code, of the
# values of the resources of the program.
RESOURCES_NAME = "__vehicle_resources__"


@dataclass(frozen=True)
class PythonTranslation(metaclass=ABCMeta):
    builtins: AnyBuiltins
    module_header: Sequence[py.stmt] = field(default_factory=tuple)
    module_footer: Sequence[py.stmt] = field(default_factory=tuple)

    def compile(
        self, py_ast: py.Module | py.Expression, path: str | Path, mode: str
    ) -> CodeType:
        try:
            py_bytecode = compile(py_ast, filename=str(path), mode=mode)
        except TypeError as e:
            raise invalid_type(py_ast, e)
        return py_bytecode

    def compile_program(
        self,
        program: vcl.Program,
        path: str | Path,
        declaration_context: dict[str, Any],
        samplers: Mapping[str, ABCSampler[Any, Tensor]],
        resources: Resources = Resources(),
    ) -> dict[str, Any]:
        """
        Compile and run a program, returning the value of each of its
        declarations, keyed by their names in the specification.

        The generated code is run in `declaration_context`, which is modified.
        Each resource declared in the program is given its value in
        `resources`, and is then also defined in `declaration_context`.

        :raises VehicleUserError: if no value was provided for one of the
            resources declared in the program.
        """
        assert isinstance(program, vcl.Main)
        resource_values = {
            declaration.name: resources.value(declaration)
            for declaration in program.declarations
            if isinstance(declaration, vcl.DefAbstract)
        }
        py_ast = self.translate_program(program)
        try:
            declaration_context["__vehicle__"] = self.builtins
            declaration_context["__vehicle_user_samplers__"] = samplers
            declaration_context[RESOURCES_NAME] = resource_values

            # Write out the source code for debugging purposes (might make this optional in future if it harms performance)
            source_str = py.unparse(py_ast)
            formatted_source_str = black.format_str(source_str, mode=black.Mode())
            python_code_path = (
                VEHICLE_PATH / "generated_python" / (Path(path).stem + ".py")
            )
            python_code_path.parent.mkdir(exist_ok=True)
            python_code_path.write_text(formatted_source_str, encoding="utf-8")

            py_bytecode = self.compile(
                formatted_source_str, path=str(python_code_path), mode="exec"
            )

            exec(py_bytecode, declaration_context)
        except TypeError as e:
            raise invalid_type(py_ast, e)
        return {
            declaration.name: declaration_context[py_identifier(declaration.name)]
            for declaration in program.declarations
            if isinstance(declaration, vcl.DefFunction)
        }

    def compile_expression(
        self,
        expression: vcl.Expression,
        path: str | Path,
        declaration_context: dict[str, Any],
    ) -> Any:
        expr = self.translate_expression(expression)
        py_ast = py.Expression(body=expr)

        declaration_context["__vehicle__"] = self.builtins

        py_bytecode = self.compile(py_ast, path, mode="eval")

        try:
            result = eval(py_bytecode, declaration_context)
            return result
        except TypeError as e:
            raise invalid_type(py_ast, e)

    def translate_program(self, program: vcl.Program) -> py.Module:
        match program:
            case vcl.Main():
                return self.translate_Main(program)
            case _:
                raise NotImplementedError(type(program).__name__)

    def translate_Main(self, program: vcl.Main) -> py.Module:
        return py.Module(
            body=[
                # NOTE: 'fractions' is imported for 'Fraction', which is used
                #       to translate finite rationals, and 'math' for 'inf'.
                *(
                    py.Import(
                        names=[
                            py.alias(name=module, asname=None, **MISSING.ast_location())
                        ],
                        **MISSING.ast_location(),
                    )
                    for module in ("fractions", "math")
                ),
                *self.module_header,
                *self.translate_declarations(iter(program.declarations)),
                *self.module_footer,
            ],
            type_ignores=[],
        )

    def translate_declarations(
        self, declarations: Iterator[vcl.Declaration]
    ) -> Iterator[py.stmt]:
        for declaration in declarations:
            yield self.translate_declaration(declaration)

    def translate_declaration(self, declaration: vcl.Declaration) -> py.stmt:
        match declaration:
            case vcl.DefFunction():
                return self.translate_DefFunction(declaration)
            case vcl.DefAbstract():
                return self.translate_DefAbstract(declaration)
            case _:
                raise NotImplementedError(type(declaration).__name__)

    def translate_binder(self, binder: vcl.Binder) -> py.arg:
        return py.arg(
            arg=py_identifier(binder.name),
            annotation=None,
            **binder.provenance.ast_location(),
        )

    def translate_expression(self, expression: vcl.Expression) -> py.expr:
        match expression:
            case vcl.Var():
                return self.translate_Var(expression)
            case vcl.Lam():
                return self.translate_Lam(expression)
            case vcl.Pi():
                return self.translate_Pi(expression)
            case vcl.Let():
                return self.translate_Let(expression)
            case vcl.Record():
                return self.translate_Record(expression)
            case vcl.RecordAcc():
                return self.translate_RecordAcc(expression)
            case vcl.BoolTensor():
                return self.translate_BoolTensor(expression)
            case vcl.BoolNot():
                return self.translate_BoolNot(expression)
            case vcl.BoolAnd():
                return self.translate_BoolAnd(expression)
            case vcl.BoolOr():
                return self.translate_BoolOr(expression)
            case vcl.BoolImplies():
                return self.translate_BoolImplies(expression)
            case vcl.BoolCompareIndex():
                return self.translate_BoolCompareIndex(expression)
            case vcl.BoolCompareNat():
                return self.translate_BoolCompareNat(expression)
            case vcl.BoolCompareRatTensor():
                return self.translate_BoolCompareRatTensor(expression)
            case vcl.BoolReduceAnd():
                return self.translate_BoolReduceAnd(expression)
            case vcl.BoolReduceOr():
                return self.translate_BoolReduceOr(expression)
            case vcl.BoolIf():
                return self.translate_BoolIf(expression)
            case vcl.RatTensor():
                return self.translate_RatTensor(expression)
            case vcl.AddRatTensor():
                return self.translate_AddRatTensor(expression)
            case vcl.SubRatTensor():
                return self.translate_SubRatTensor(expression)
            case vcl.MulRatTensor():
                return self.translate_MulRatTensor(expression)
            case vcl.DivRatTensor():
                return self.translate_DivRatTensor(expression)
            case vcl.MinRatTensor():
                return self.translate_MinRatTensor(expression)
            case vcl.MaxRatTensor():
                return self.translate_MaxRatTensor(expression)
            case vcl.PowRatTensor():
                return self.translate_PowRatTensor(expression)
            case vcl.LogRatTensor():
                return self.translate_LogRatTensor(expression)
            case vcl.ExpRatTensor():
                return self.translate_ExpRatTensor(expression)
            case vcl.NegRatTensor():
                return self.translate_NegRatTensor(expression)
            case vcl.ReduceAddRatTensor():
                return self.translate_ReduceAddRatTensor(expression)
            case vcl.ReduceMulRatTensor():
                return self.translate_ReduceMulRatTensor(expression)
            case vcl.ReduceMinRatTensor():
                return self.translate_ReduceMinRatTensor(expression)
            case vcl.ReduceMaxRatTensor():
                return self.translate_ReduceMaxRatTensor(expression)
            case vcl.SearchRatTensor():
                return self.translate_SearchRatTensor(expression)
            case vcl.WhereTensor():
                return self.translate_WhereTensor(expression)
            case vcl.Dimension():
                return self.translate_Dimension(expression)
            case vcl.DimensionIndex():
                return self.translate_DimensionIndex(expression)
            case vcl.IndexTensor():
                return self.translate_IndexTensor(expression)
            case vcl.ConstTensor():
                return self.translate_ConstTensor(expression)
            case vcl.Transpose():
                return self.translate_Transpose(expression)
            case vcl.StackTensor():
                return self.translate_StackTensor(expression)
            case vcl.AtTensor():
                return self.translate_AtTensor(expression)
            case vcl.ForeachTensor():
                return self.translate_ForeachTensor(expression)
            case vcl.MapTensor():
                return self.translate_MapTensor(expression)
            case vcl.VectorLiteral():
                return self.translate_VectorLiteral(expression)
            case vcl.AtVector():
                return self.translate_AtVector(expression)
            case vcl.ForeachVector():
                return self.translate_ForeachVector(expression)
            case vcl.ListNil():
                return self.translate_ListNil(expression)
            case vcl.ListCons():
                return self.translate_ListCons(expression)
            case vcl.FoldList():
                return self.translate_FoldList(expression)
            case vcl.MapList():
                return self.translate_MapList(expression)
            case vcl.ReverseList():
                return self.translate_ReverseList(expression)
            case vcl.AppendList():
                return self.translate_AppendList(expression)
            case _:
                raise NotImplementedError(type(expression).__name__)

    def translate_DefFunction(self, declaration: vcl.DefFunction) -> py.stmt:
        body = declaration.body
        if isinstance(body, vcl.Lam):
            return py.FunctionDef(
                name=py_identifier(declaration.name),
                args=py_binder(*map(self.translate_binder, body.binders)),
                body=[
                    py.Return(
                        value=self.translate_expression(body.body),
                        **MISSING.ast_location(),
                    )
                ],
                decorator_list=[],
                **MISSING.ast_location(),
            )
        else:
            return py.Assign(
                targets=[
                    py.Name(
                        id=py_identifier(declaration.name),
                        ctx=py.Store(),
                        **MISSING.ast_location(),
                    )
                ],
                value=self.translate_expression(declaration.body),
                **MISSING.ast_location(),
            )

    def translate_DefAbstract(self, declaration: vcl.DefAbstract) -> py.stmt:
        """A resource, whose value is looked up in the values of the resources."""
        return py.Assign(
            targets=[
                py.Name(
                    id=py_identifier(declaration.name),
                    ctx=py.Store(),
                    **MISSING.ast_location(),
                )
            ],
            value=py_subscript(
                py_name(RESOURCES_NAME),
                py.Constant(value=declaration.name, **MISSING.ast_location()),
            ),
            **MISSING.ast_location(),
        )

    def translate_Var(self, expression: vcl.Var) -> py.expr:
        return py_app(
            py_name(expression.name),
            *map(self.translate_expression, expression.arguments),
        )

    def translate_Lam(self, expression: vcl.Lam) -> py.expr:
        return py.Lambda(
            args=py_binder(*map(self.translate_binder, expression.binders)),
            body=self.translate_expression(expression.body),
            **MISSING.ast_location(),
        )

    def translate_Pi(self, expression: vcl.Pi) -> py.expr:
        raise EraseType()

    def translate_Let(self, expression: vcl.Let) -> py.expr:
        return py_app(
            py.Lambda(
                args=py_binder(self.translate_binder(expression.binder)),
                body=self.translate_expression(expression.body),
                **MISSING.ast_location(),
            ),
            self.translate_expression(expression.bound),
        )

    def translate_Record(self, expression: vcl.Record) -> py.expr:
        """Translate Record to a dictionary literal."""
        fields = expression.fields

        keys: list[py.expr | None] = []
        values: list[py.expr] = []
        for field_name, field_value in fields:
            keys.append(py.Constant(value=field_name, **MISSING.ast_location()))
            values.append(self.translate_expression(field_value))

        result = py.Dict(keys=keys, values=values, **MISSING.ast_location())
        return result

    def translate_RecordAcc(self, expression: vcl.RecordAcc) -> py.expr:
        """Translate record accessor to '<expr>[field](<args>)."""
        return py_app(
            py.Subscript(
                value=self.translate_expression(expression.record),
                slice=py.Constant(value=expression.field, **MISSING.ast_location()),
                ctx=py.Load(),
                **MISSING.ast_location(),
            ),
            *map(self.translate_expression, expression.arguments),
        )

    def translate_BoolTensor(self, expression: vcl.BoolTensor) -> py.expr:
        return py_tensor("BoolElementType", expression.contents)

    def translate_BoolNot(self, expression: vcl.BoolNot) -> py.expr:
        return py_app(py_builtin("BoolNot"), self.translate_expression(expression.x))

    def translate_BoolAnd(self, expression: vcl.BoolAnd) -> py.expr:
        return py_app(
            py_builtin("BoolAnd"),
            self.translate_expression(expression.x),
            self.translate_expression(expression.y),
        )

    def translate_BoolOr(self, expression: vcl.BoolOr) -> py.expr:
        return py_app(
            py_builtin("BoolOr"),
            self.translate_expression(expression.x),
            self.translate_expression(expression.y),
        )

    def translate_BoolImplies(self, expression: vcl.BoolImplies) -> py.expr:
        return py_app(
            py_builtin("BoolImplies"),
            self.translate_expression(expression.x),
            self.translate_expression(expression.y),
        )

    def translate_BoolCompareIndex(self, expression: vcl.BoolCompareIndex) -> py.expr:
        return py_app(
            py_builtin("BoolCompareIndex"),
            py.Constant(value=expression.op, **MISSING.ast_location()),
            self.translate_expression(expression.x),
            self.translate_expression(expression.y),
        )

    def translate_BoolCompareNat(self, expression: vcl.BoolCompareNat) -> py.expr:
        return py_app(
            py_builtin("BoolCompareNat"),
            py.Constant(value=expression.op, **MISSING.ast_location()),
            self.translate_expression(expression.x),
            self.translate_expression(expression.y),
        )

    def translate_BoolCompareRatTensor(
        self, expression: vcl.BoolCompareRatTensor
    ) -> py.expr:
        return py_app(
            py_builtin("BoolCompareRatTensor"),
            py.Constant(value=expression.op, **MISSING.ast_location()),
            self.translate_expression(expression.p_dims),
            self.translate_expression(expression.r_dims),
            self.translate_expression(expression.x),
            self.translate_expression(expression.y),
        )

    def translate_BoolReduceAnd(self, expression: vcl.BoolReduceAnd) -> py.expr:
        return py_app(
            py_builtin("BoolReduceAnd"), self.translate_expression(expression.x)
        )

    def translate_BoolReduceOr(self, expression: vcl.BoolReduceOr) -> py.expr:
        return py_app(
            py_builtin("BoolReduceOr"), self.translate_expression(expression.x)
        )

    def translate_BoolIf(self, expression: vcl.BoolIf) -> py.expr:
        return py_app(
            py_builtin("BoolIf"),
            self.translate_expression(expression.c),
            self.translate_expression(expression.x),
            self.translate_expression(expression.y),
        )

    def translate_RatTensor(self, expression: vcl.RatTensor) -> py.expr:
        """Translate RatTensor to tensor creation."""
        return py_tensor("RatElementType", expression.contents)

    def translate_AddRatTensor(self, expression: vcl.AddRatTensor) -> py.expr:
        """Translate AddRatTensor to builtin call."""
        return py_app(
            py_builtin("AddRatTensor"),
            self.translate_expression(expression.x),
            self.translate_expression(expression.y),
        )

    def translate_SubRatTensor(self, expression: vcl.SubRatTensor) -> py.expr:
        """Translate SubRatTensor to builtin call."""
        return py_app(
            py_builtin("SubRatTensor"),
            self.translate_expression(expression.x),
            self.translate_expression(expression.y),
        )

    def translate_MulRatTensor(self, expression: vcl.MulRatTensor) -> py.expr:
        """Translate MulRatTensor to builtin call."""
        return py_app(
            py_builtin("MulRatTensor"),
            self.translate_expression(expression.x),
            self.translate_expression(expression.y),
        )

    def translate_DivRatTensor(self, expression: vcl.DivRatTensor) -> py.expr:
        """Translate DivRatTensor to builtin call."""
        return py_app(
            py_builtin("DivRatTensor"),
            self.translate_expression(expression.x),
            self.translate_expression(expression.y),
        )

    def translate_MinRatTensor(self, expression: vcl.MinRatTensor) -> py.expr:
        """Translate MinRatTensor to builtin call."""
        return py_app(
            py_builtin("MinRatTensor"),
            self.translate_expression(expression.x),
            self.translate_expression(expression.y),
        )

    def translate_MaxRatTensor(self, expression: vcl.MaxRatTensor) -> py.expr:
        """Translate MaxRatTensor to builtin call."""
        return py_app(
            py_builtin("MaxRatTensor"),
            self.translate_expression(expression.x),
            self.translate_expression(expression.y),
        )

    def translate_PowRatTensor(self, expression: vcl.PowRatTensor) -> py.expr:
        """Translate PowRatTensor to builtin call."""
        return py_app(
            py_builtin("PowRatTensor"),
            self.translate_expression(expression.x),
            self.translate_expression(expression.y),
        )

    def translate_LogRatTensor(self, expression: vcl.LogRatTensor) -> py.expr:
        """Translate LogRatTensor to builtin call."""
        return py_app(
            py_builtin("LogRatTensor"), self.translate_expression(expression.x)
        )

    def translate_ExpRatTensor(self, expression: vcl.ExpRatTensor) -> py.expr:
        """Translate ExpRatTensor to builtin call."""
        return py_app(
            py_builtin("ExpRatTensor"), self.translate_expression(expression.x)
        )

    def translate_NegRatTensor(self, expression: vcl.NegRatTensor) -> py.expr:
        """Translate NegRatTensor to builtin call."""
        return py_app(
            py_builtin("NegRatTensor"), self.translate_expression(expression.x)
        )

    def translate_ReduceAddRatTensor(
        self, expression: vcl.ReduceAddRatTensor
    ) -> py.expr:
        """Translate ReduceAddRatTensor to builtin call."""
        return py_app(
            py_builtin("ReduceAddRatTensor"), self.translate_expression(expression.x)
        )

    def translate_ReduceMulRatTensor(
        self, expression: vcl.ReduceMulRatTensor
    ) -> py.expr:
        """Translate ReduceMulRatTensor to builtin call."""
        return py_app(
            py_builtin("ReduceMulRatTensor"), self.translate_expression(expression.x)
        )

    def translate_ReduceMinRatTensor(
        self, expression: vcl.ReduceMinRatTensor
    ) -> py.expr:
        """Translate ReduceMinRatTensor to builtin call."""
        return py_app(
            py_builtin("ReduceMinRatTensor"), self.translate_expression(expression.x)
        )

    def translate_ReduceMaxRatTensor(
        self, expression: vcl.ReduceMaxRatTensor
    ) -> py.expr:
        """Translate ReduceMaxRatTensor to builtin call."""
        return py_app(
            py_builtin("ReduceMaxRatTensor"), self.translate_expression(expression.x)
        )

    def translate_SearchRatTensor(self, expression: vcl.SearchRatTensor) -> py.expr:
        """Translate SearchRatTensor to a call of the sampler of each of its
        variables in turn, the first outermost."""
        result = self.translate_expression(expression.body)
        for variable in reversed(expression.variables):
            sampler_call = py_app(
                py_subscript(
                    py_qualified_name("__vehicle_user_samplers__"),
                    py.Constant(value=variable.binder.name, **MISSING.ast_location()),
                ),
                self.translate_expression(variable.dims),
                self.translate_expression(variable.lower_bound),
                self.translate_expression(variable.upper_bound),
                py.Lambda(
                    args=py_binder(self.translate_binder(variable.binder)),
                    body=result,
                    **MISSING.ast_location(),
                ),
            )
            result = py_app(py_builtin("ReduceMinRatTensor"), sampler_call)
        return result

    def translate_WhereTensor(self, expression: vcl.WhereTensor) -> py.expr:
        """Translate WhereTensor to builtin call."""
        return py_app(
            py_builtin("WhereTensor"),
            self.translate_expression(expression.input_tensor),
            self.translate_expression(expression.condition),
            self.translate_expression(expression.false_value),
        )

    def translate_Dimension(self, expression: vcl.Dimension) -> py.expr:
        """Translate Dimension to constant."""
        return py.Constant(value=expression.value, **MISSING.ast_location())

    def translate_DimensionIndex(self, expression: vcl.DimensionIndex) -> py.expr:
        """Translate DimensionIndex to constant."""
        return py.Constant(value=expression.i, **MISSING.ast_location())

    def translate_IndexTensor(self, expression: vcl.IndexTensor) -> py.expr:
        """Translate IndexTensor to tensor creation."""
        return py_tensor("IndexElementType", expression.contents)

    def translate_ConstTensor(self, expression: vcl.ConstTensor) -> py.expr:
        return py_app(
            py_builtin("ConstTensor"),
            py_element_type(expression.element_type),
            self.translate_expression(expression.c),
            self.translate_expression(expression.ds),
        )

    def translate_StackTensor(self, expression: vcl.StackTensor) -> py.expr:
        """Translate StackTensor to builtin call."""
        return py_app(
            py_builtin("StackTensor"),
            py_element_type(expression.element_type),
            py_tuple([self.translate_expression(x) for x in expression.xs]),
        )

    def translate_Transpose(self, expression: vcl.Transpose) -> py.expr:
        """Translate Transpose to builtin call."""
        return py_app(py_builtin("Transpose"), self.translate_expression(expression.xs))

    def translate_AtTensor(self, expression: vcl.AtTensor) -> py.expr:
        """Translate AtTensor to builtin call."""
        return py_app(
            py_builtin("AtTensor"),
            self.translate_expression(expression.xs),
            self.translate_expression(expression.i),
        )

    def translate_ForeachTensor(self, expression: vcl.ForeachTensor) -> py.expr:
        """Translate ForeachTensor to builtin call."""
        return py_app(
            py_builtin("ForeachTensor"),
            self.translate_expression(expression.size),
            self.translate_expression(expression.function),
        )

    def translate_MapTensor(self, expression: vcl.MapTensor) -> py.expr:
        """Translate MapTensor to builtin call."""
        return py_app(
            py_builtin("MapTensor"),
            self.translate_expression(expression.function),
            self.translate_expression(expression.xs),
        )

    def translate_VectorLiteral(self, expression: vcl.VectorLiteral) -> py.expr:
        """Translate VectorLiteral to a list display, as vectors are lists."""
        return py.List(
            elts=[self.translate_expression(x) for x in expression.elements],
            ctx=py.Load(),
            **MISSING.ast_location(),
        )

    def translate_AtVector(self, expression: vcl.AtVector) -> py.expr:
        """Translate AtVector to a subscript, as vectors are lists."""
        return py_subscript(
            self.translate_expression(expression.xs),
            self.translate_expression(expression.i),
        )

    def translate_ForeachVector(self, expression: vcl.ForeachVector) -> py.expr:
        """Translate ForeachVector to builtin call."""
        return py_app(
            py_builtin("ForeachVector"),
            self.translate_expression(expression.size),
            self.translate_expression(expression.function),
        )

    def translate_ListNil(self, expression: vcl.ListNil) -> py.expr:
        """Translate ListNil to the empty tuple."""
        return py_tuple([])

    def translate_ListCons(self, expression: vcl.ListCons) -> py.expr:
        """Translate a chain of ListCons to a tuple display, e.g. `(x, y)`, or
        `(x, y, *xs)` when the chain does not end in ListNil."""
        elements: list[py.expr] = []
        rest: vcl.Expression = expression
        while isinstance(rest, vcl.ListCons):
            elements.append(self.translate_expression(rest.x))
            rest = rest.xs
        if not isinstance(rest, vcl.ListNil):
            elements.append(
                py.Starred(
                    value=self.translate_expression(rest),
                    ctx=py.Load(),
                    **MISSING.ast_location(),
                )
            )
        return py_tuple(elements)

    def translate_FoldList(self, expression: vcl.FoldList) -> py.expr:
        """Translate FoldList to builtin call."""
        return py_app(
            py_builtin("FoldList"),
            self.translate_expression(expression.function),
            self.translate_expression(expression.initial),
            self.translate_expression(expression.xs),
        )

    def translate_MapList(self, expression: vcl.MapList) -> py.expr:
        """Translate MapList to builtin call."""
        return py_app(
            py_builtin("MapList"),
            self.translate_expression(expression.function),
            self.translate_expression(expression.xs),
        )

    def translate_ReverseList(self, expression: vcl.ReverseList) -> py.expr:
        """Translate ReverseList to builtin call."""
        return py_app(
            py_builtin("ReverseList"), self.translate_expression(expression.xs)
        )

    def translate_AppendList(self, expression: vcl.AppendList) -> py.expr:
        """Translate AppendList to builtin call."""
        return py_app(
            py_builtin("AppendList"),
            self.translate_expression(expression.xs),
            self.translate_expression(expression.ys),
        )


################################################################################
### Helper methods
################################################################################


def py_identifier(name: vcl.Name) -> str:
    """Make a valid Python identifier from a Vehicle name.

    Most names are already valid identifiers, but some generated names are
    not, e.g. the variable `r.a` introduced for the field `a` when quantifying
    over a variable `r` whose type is a record.
    """
    if name.isidentifier() and not keyword.iskeyword(name):
        return name
    return "_vcl_" + re.sub(r"\W", lambda m: f"_{ord(m.group()):x}_", name)


def py_name(name: vcl.Name) -> py.Name:
    """Make a name."""
    return py.Name(
        id=py_identifier(name),
        ctx=py.Load(),
        **MISSING.ast_location(),
    )


def py_qualified_name(*parts: vcl.Name) -> py.expr:
    """Make a qualified name."""
    if not parts:
        raise ValueError("A qualified name should have at least one part.")

    def py_attribute(value: py.expr, attr: str) -> py.expr:
        return py.Attribute(
            value=value, attr=attr, ctx=py.Load(), **MISSING.ast_location()
        )

    initial: py.expr = py_name(parts[0])
    return reduce(py_attribute, parts[1:], initial)


def py_binder(*args: py.arg) -> py.arguments:
    """Make a binder which only uses args."""
    return py.arguments(
        posonlyargs=[],
        args=list(args),
        vararg=None,
        kwonlyargs=[],
        kw_defaults=[],
        kwarg=None,
        defaults=[],
    )


def py_builtin(builtin: str) -> py.expr:
    """Make a builtin function call."""
    return py_qualified_name("__vehicle__", builtin)


def py_subscript(value: py.expr, slice: py.expr) -> py.expr:
    """Make a subscript expression."""
    return py.Subscript(
        value=value, slice=slice, ctx=py.Load(), **MISSING.ast_location()
    )


def py_app(function: py.expr, *arguments: py.expr) -> py.expr:
    """Make a function call: function(arguments[0],...,arguments[n])"""
    if not arguments:
        return function

    return py.Call(
        func=function,
        args=list(arguments),
        keywords=[],
        **MISSING.ast_location(),
    )


def py_fraction(value: Fraction) -> py.expr:
    return py_app(
        py_qualified_name("fractions", "Fraction"),
        py.Constant(
            value=value.numerator,
            **MISSING.ast_location(),
        ),
        py.Constant(
            value=value.denominator,
            **MISSING.ast_location(),
        ),
    )


def py_extended_fraction(value: vcl.ExtendedFraction) -> py.expr:
    match value:
        case vcl.Finite(value=inner):
            return py_fraction(inner)
        case vcl.PosInfinity():
            return py_qualified_name("math", "inf")
        case vcl.NegInfinity():
            return py.UnaryOp(
                op=py.USub(),
                operand=py_qualified_name("math", "inf"),
                **MISSING.ast_location(),
            )
        case _:
            raise ValueError(f"Unknown extended rational type: {type(value)}")


def py_scalar(value: vcl.DType) -> py.expr:
    """Make a scalar."""
    match value:
        case vcl.ExtendedFraction():
            return py_extended_fraction(value)
        case _:
            return py.Constant(
                value=value,
                **MISSING.ast_location(),
            )


def py_tuple(elements: list[py.expr]) -> py.expr:
    """Make a tuple."""
    return py.Tuple(
        elts=list(elements),
        ctx=py.Load(),
        **MISSING.ast_location(),
    )


def py_element_type(element_type: vcl.TensorElementType) -> py.expr:
    """Make a tensor element type, passed to the builtins that create tensors."""
    return py.Constant(value=element_type, **MISSING.ast_location())


def py_tensor(
    element_type: vcl.TensorElementType, tensor: vcl.Tensor[vcl.DType]
) -> py.expr:
    """Make a tensor literal."""
    match tensor:
        case vcl.DenseTensor():
            return py_app(
                py_builtin("DenseTensor"),
                py_element_type(element_type),
                py_tuple([py_scalar(val) for val in tensor.values]),
                py_tuple(
                    [
                        py.Constant(value=dim, **MISSING.ast_location())
                        for dim in tensor.shape
                    ]
                ),
            )
        case vcl.ConstantTensor():
            return py_app(
                py_builtin("ConstTensor"),
                py_element_type(element_type),
                py_scalar(tensor.value),
                py_tuple(
                    [
                        py.Constant(value=dim, **MISSING.ast_location())
                        for dim in tensor.shape
                    ]
                ),
            )
        case _:
            raise ValueError(f"Unknown tensor type: {type(tensor)}")
