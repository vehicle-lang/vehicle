from typing import Any, Callable

from typing_extensions import Protocol

from ..compiler.typing import ITP as ITP
from ..compiler.typing import CustomDifferentiableLogic as CustomDifferentiableLogic
from ..compiler.typing import DeclarationName as DeclarationName
from ..compiler.typing import DifferentiableLogic as DifferentiableLogic
from ..compiler.typing import DL2DifferentiableLogic as DL2DifferentiableLogic
from ..compiler.typing import Explicit as Explicit
from ..compiler.typing import ExportTarget as ExportTarget
from ..compiler.typing import LossMode as LossMode
from ..compiler.typing import (
    QLLAdditiveDifferentiableLogic as QLLAdditiveDifferentiableLogic,
)
from ..compiler.typing import QueryFormat as QueryFormat
from ..compiler.typing import Target as Target
from ..compiler.typing import VehicleDifferentiableLogic as VehicleDifferentiableLogic


class _SamplerProtocol(Protocol):
    def get_loss(self, *args: Any, **kwargs: Any) -> Any: ...


TranslationFactory = Callable[[], Any]
SamplerFactory = Callable[[], _SamplerProtocol]
