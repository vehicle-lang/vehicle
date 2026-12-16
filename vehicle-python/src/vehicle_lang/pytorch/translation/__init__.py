import ast as py
from dataclasses import dataclass

from ...common.translation import PythonTranslation
from ._builtins import PyTorchBuiltins

################################################################################
### PyTorch Translation
################################################################################


@dataclass(frozen=True, init=False)
class PyTorchTranslation(PythonTranslation):
    def __init__(self) -> None:
        super().__init__(
            builtins=PyTorchBuiltins(),
            module_header=[
                py.Import(
                    names=[
                        py.alias(
                            name="torch",
                            asname=None,
                            lineno=0,
                            col_offset=0,
                        )
                    ],
                    lineno=0,
                    col_offset=0,
                )
            ],
        )
