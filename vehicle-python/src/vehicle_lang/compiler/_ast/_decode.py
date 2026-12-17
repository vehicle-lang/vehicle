import collections.abc
import fractions
from abc import ABCMeta, abstractmethod
from dataclasses import MISSING, dataclass, field, fields, is_dataclass
from typing import (
    Any,
    Callable,
    Dict,
    Generic,
    Iterator,
    List,
    Optional,
    Sequence,
    Type,
    cast,
)

from typing_extensions import (
    Literal,
    TypeAlias,
    TypeVar,
    Union,
    assert_never,
    get_args,
    get_origin,
    override,
)

_S = TypeVar("_S")
_T = TypeVar("_T")
_Class = TypeVar("_Class", bound=type)


JsonValue: TypeAlias = (
    None
    | str
    | bool
    | int
    | float
    | complex
    | List["JsonValue"]
    | dict[str, "JsonValue"]
)


# The classes annotated with `@haskell`. These are recorded here, rather than by
# an attribute on the class, as subclasses would inherit the attribute.
_HASKELL_CLASSES: set[type] = set()


def haskell(cls: _Class) -> _Class:
    """
    Marks a class whose layout is determined by a type in the Haskell
    implementation, and whose values are decoded from the JSON that Haskell
    produces.

    Such a class must be kept in sync with its Haskell counterpart:

    * A class representing a constructor must have the same name as it.
    * If the constructor is a record, the fields must have the same names as the
      record's fields. Otherwise they must be in the same order as the
      constructor's arguments.
    * A Haskell type with several constructors is represented by an abstract base
      class, with a direct subclass for each constructor.

    The annotation is required by `decode`, which raises a `TypeError` for any
    dataclass without it. It is not inherited, so each subclass must also be
    annotated. Nothing checks that the class actually matches the Haskell type.
    """
    _HASKELL_CLASSES.add(cls)
    return cls


def _check_haskell(cls: type) -> None:
    # This is a mistake in the Python code rather than in the value being decoded,
    # so it is not a `DecodeError`, which may be caught to try another decoding.
    if cls not in _HASKELL_CLASSES:
        raise TypeError(
            f"Cannot decode {_type_name(cls)} as it is not annotated with @haskell"
        )


@dataclass
class DecodeError(Exception):
    value: JsonValue
    cls: Any
    reason: Optional[str] = None
    telescope: Sequence[tuple[Type[Any], str]] = ()

    def __str__(self) -> str:
        expected_type_str = _type_name(self.cls)
        found_type_str = _type_name(type(self.value))
        telescope_str = " > ".join(
            [f"{_type_name(cls)}.{fld}" for cls, fld in self.telescope]
        )
        value_str = _repr(self.value)
        return "".join(
            [
                f"Could not decode value of type {found_type_str} as {expected_type_str}",
                f": {self.reason}." if self.reason else ".",
                f" ({telescope_str})" if self.telescope else "",
                f"\n{value_str}",
            ]
        )


class Decoder(Generic[_T], metaclass=ABCMeta):
    @abstractmethod
    def decode(
        self,
        decoder: "JsonDecoder",
        cls_origin: Any,
        cls_args: tuple[Any, ...],
        value: JsonValue,
    ) -> _T: ...


class TaggedObjectDecoder(Decoder[_T]):
    TAG: str = "tag"
    CONTENTS: str = "contents"

    @staticmethod
    def _find_class(
        cls: Type[_T],
        cls_name: str,  # pyright: ignore[reportSelfClsParameterName]
    ) -> Optional[Type[_T]]:
        """
        Find a subclass by name.
        """
        for subcls in TaggedObjectDecoder._class_and_subclasses(cls):
            if subcls.__name__ == cls_name:
                return subcls
        return None

    @staticmethod
    def _class_and_subclasses(
        cls: Type[_T],  # pyright: ignore[reportSelfClsParameterName]
    ) -> Iterator[Type[_T]]:
        """
        Iterate over a class and its subclasses.
        """
        yield cls
        yield from cls.__subclasses__()

    @staticmethod
    def _resolve_field_type(
        cls_origin: Type[Any],
        cls_args: tuple[Any, ...],
        fld_type: Type[_S],
    ) -> Type[_S]:
        # If the class type does not have  __parameters__, there are no type parameters to resolve:
        if not hasattr(cls_origin, "__parameters__"):
            return fld_type
        # If the field type has __args__, we need to resolve type arguments recursively:
        args = get_args(fld_type)
        if args:
            origin = get_origin(fld_type)

            resolved_args = tuple(
                TaggedObjectDecoder._resolve_field_type(
                    cls_origin, cls_args, fld_type_arg
                )
                for fld_type_arg in args
            )

            if origin is not None:
                return cast(Type[_S], origin[resolved_args])
            else:
                return fld_type
        # If the field type is a type variable, resolve it to the corresponding type argument:
        try:
            fld_type_index = cls_origin.__parameters__.index(fld_type)
        except ValueError:
            return fld_type
        if fld_type_index < len(cls_args):
            return cast(Type[_S], cls_args[fld_type_index])
        else:
            raise ValueError(
                f"Unbound type variable {fld_type} in {cls_origin.__name__}"
            )

    @override
    def decode(
        self,
        decoder: "JsonDecoder",
        cls_origin: Type[_T],
        cls_args: tuple[Any, ...],
        value: JsonValue,
    ) -> _T:
        if not is_dataclass(cls_origin):
            raise DecodeError(value, cls_origin, "not a dataclass")
        _check_haskell(cls_origin)

        if not isinstance(value, Dict):
            raise DecodeError(value, cls_origin, "expected dict")

        # Find the subclass
        if self.TAG not in value:
            raise DecodeError(value, cls_origin, f"missing field '{self.TAG}'")

        subcls_name: str = decoder.decode(str, value[self.TAG])
        subcls_origin: Optional[Type[_T]] = TaggedObjectDecoder._find_class(
            cast(Type[_T], cls_origin), subcls_name
        )
        if subcls_origin is None:
            raise DecodeError(value, cls_origin, f"could not find class {subcls_name}")
        if not is_dataclass(subcls_origin):
            raise DecodeError(value, subcls_origin, "not a dataclass")
        _check_haskell(subcls_origin)

        # Check if subcls requires any arguments:
        init_fields: List[tuple[str, Type[Any], bool]] = [
            (
                fld.name,
                TaggedObjectDecoder._resolve_field_type(
                    cls_origin, cls_args, cast(type, fld.type)
                ),
                fld.default is MISSING and fld.default_factory is MISSING,
            )
            for fld in fields(subcls_origin)
            if fld.init
        ]

        # Reject unknown fields, so that a field added in Haskell but not in
        # Python is an error rather than being silently ignored:
        known_fields = {self.TAG, self.CONTENTS}
        if self.CONTENTS not in value:
            known_fields.update(fld_name for fld_name, _, _ in init_fields)
        unknown_fields = [key for key in value if key not in known_fields]
        if unknown_fields:
            raise DecodeError(
                value, subcls_origin, f"unknown fields {', '.join(unknown_fields)}"
            )

        if len(init_fields) == 0:
            if self.CONTENTS in value and value[self.CONTENTS]:
                raise DecodeError(
                    value, subcls_origin, f"unused field '{self.CONTENTS}'"
                )
            else:
                return subcls_origin()

        # If CONTENTS field is present, decode arguments by position:
        if self.CONTENTS in value:
            value_args = value[self.CONTENTS]

            # Special case: If there is only one required argument
            required_init_fld_types = [
                fld_type
                for _fld_name, fld_type, fld_required in init_fields
                if fld_required
            ]
            if len(required_init_fld_types) == 1:
                try:
                    fld_type = required_init_fld_types[0]
                    arg: Any = decoder.decode(fld_type, value_args)
                    return subcls_origin(*[arg])
                except DecodeError:
                    value_args = [value_args]

            # Decode arguments by position:
            if not isinstance(value_args, List):
                raise DecodeError(value, subcls_origin, "expected list")

            if len(value_args) > len(init_fields):
                raise DecodeError(
                    value,
                    subcls_origin,
                    f"expected at most {len(init_fields)} values, found {len(value_args)}",
                )

            args: List[Any] = []

            for index, (fld_name, fld_type, fld_required) in enumerate(
                init_fields, start=0
            ):
                if index < len(value_args):
                    try:
                        args.append(decoder.decode(fld_type, value_args[index]))
                    except DecodeError as e:
                        raise DecodeError(
                            e.value,
                            e.cls,
                            e.reason,
                            telescope=((subcls_origin, fld_name), *e.telescope),
                        )
                elif fld_required:
                    raise DecodeError(
                        value, subcls_origin, f"missing value for {fld_name}"
                    )

            return subcls_origin(*args)

        # If CONTENTS field is absent, decode arguments by name:
        else:
            kwargs: dict[str, Any] = {}

            for fld_name, fld_type, fld_required in init_fields:
                value_kwarg = value.get(fld_name, MISSING)
                if value_kwarg is MISSING and fld_required:
                    raise DecodeError(
                        value, subcls_origin, f"missing value for {fld_name}"
                    )
                elif value_kwarg is not MISSING:
                    try:
                        kwargs[fld_name] = decoder.decode(fld_type, value_kwarg)
                    except DecodeError as e:
                        raise DecodeError(
                            e.value,
                            e.cls,
                            e.reason,
                            telescope=((subcls_origin, fld_name), *e.telescope),
                        )
            return subcls_origin(**kwargs)


def _decode_None(value: JsonValue) -> None:
    if value is not None:
        raise DecodeError(value, None, "expected None")
    return value


def _decode_str(value: JsonValue) -> str:
    if not isinstance(value, str):
        raise DecodeError(value, str, "expected str")
    return value


def _decode_bool(value: JsonValue) -> bool:
    if not isinstance(value, bool):
        raise DecodeError(value, bool, "expected bool")
    return value


def _decode_int(value: JsonValue) -> int:
    if not isinstance(value, int):
        raise DecodeError(value, int, "expected int")
    return value


def _decode_float(value: JsonValue) -> float:
    if not isinstance(value, (int, float)):
        raise DecodeError(value, float, "expected int or float")
    return value


def _decode_complex(value: JsonValue) -> complex:
    if not isinstance(value, (int, float, complex)):
        raise DecodeError(value, complex, "expected int, float, or complex")
    return value


class TupleDecoder(Decoder[Any]):
    @override
    def decode(
        self,
        decoder: "JsonDecoder",
        cls_origin: Any,
        cls_args: tuple[Any, ...],
        value: JsonValue,
    ) -> Any:
        if cls_origin is not tuple:
            raise DecodeError(value, cls_origin, "expected tuple")

        if not isinstance(value, List):
            raise DecodeError(value, cls_origin, "expected list")

        # tuple[()]
        if len(cls_args) == 1 and cls_args[0] == ():
            if not value:
                return ()
            else:
                raise DecodeError(value, cls_origin, "mismatched length")

        # tuple[_T, ...]
        if len(cls_args) == 2 and cls_args[1] is ...:
            return tuple([decoder.decode(cls_args[0], item) for item in value])

        # tuple[_P]
        if len(cls_args) != len(value):
            raise DecodeError(value, cls_origin, "mismatched length")

        return tuple(
            decoder.decode(cls_item, item) for cls_item, item in zip(cls_args, value)
        )


class ListDecoder(Decoder[List[_T]]):
    @override
    def decode(
        self,
        decoder: "JsonDecoder",
        cls_origin: Type[List[_T]],
        cls_args: tuple[Any, ...],
        value: JsonValue,
    ) -> List[_T]:
        if not isinstance(value, List):
            raise DecodeError(value, cls_origin, "expected list")

        if len(cls_args) <= 0:
            raise DecodeError(value, cls_origin, "list type requires an argument")

        if len(cls_args) >= 2:
            raise DecodeError(
                value, cls_origin, f"too many arguments: {', '.join(cls_args)}"
            )

        cls_item = cls_args[0]
        return [decoder.decode(cls_item, item) for item in value]


class DictDecoder(Decoder[dict[_S, _T]]):
    @override
    def decode(
        self,
        decoder: "JsonDecoder",
        cls_origin: Type[dict[_S, _T]],
        cls_args: tuple[Any, ...],
        value: JsonValue,
    ) -> dict[_S, _T]:
        if not isinstance(value, Dict):
            raise DecodeError(value, cls_origin, "expected dict")

        if len(cls_args) <= 1:
            raise DecodeError(value, cls_origin, "dict type requires arguments")

        if len(cls_args) >= 3:
            raise DecodeError(
                value, cls_origin, f"too many arguments: {', '.join(cls_args)}"
            )

        cls_S = cls_args[0]
        cls_T = cls_args[1]

        return {
            decoder.decode(cls_S, key): decoder.decode(cls_T, val)
            for key, val in value.items()
        }


class LiteralDecoder(Decoder[Any]):
    @override
    def decode(
        self,
        decoder: "JsonDecoder",
        cls_origin: Any,
        cls_args: tuple[Any, ...],
        value: JsonValue,
    ) -> Any:
        if value in cls_args:
            return value
        else:
            reason = f"expected value to be one of {', '.join(_type_name(cls_arg) for cls_arg in cls_args)}, found {_repr(value)}"
            raise DecodeError(value, cls_origin, reason)


class UnionDecoder(Decoder[Any]):
    @override
    def decode(
        self,
        decoder: "JsonDecoder",
        cls_origin: Any,
        cls_args: tuple[Any, ...],
        value: JsonValue,
    ) -> Any:
        for cls_arg in cls_args:
            try:
                return decoder.decode(cls_arg, value)
            except DecodeError:
                continue
        reason = f"expected value to be of type {' | '.join(_type_name(cls_arg) for cls_arg in cls_args)}, found {_type_name(value)}"
        raise DecodeError(value, cls_origin, reason)


class FractionDecoder(Decoder[fractions.Fraction]):
    @override
    def decode(
        self,
        decoder: "JsonDecoder",
        cls_origin: Type[fractions.Fraction],
        cls_args: tuple[Any, ...],
        value: JsonValue,
    ) -> fractions.Fraction:
        if not isinstance(value, Dict):
            raise DecodeError(value, fractions.Fraction, "expected dict")
        if "numerator" not in value:
            raise DecodeError(value, fractions.Fraction, "missing field 'numerator'")
        numerator: int = decoder.decode(int, value["numerator"])
        if "denominator" not in value:
            raise DecodeError(value, fractions.Fraction, "missing field 'denominator'")
        denominator: int = decoder.decode(int, value["denominator"])
        return fractions.Fraction(numerator, denominator)


AnyDecoder: TypeAlias = Decoder[Any] | Callable[[JsonValue], Any]


@dataclass(frozen=True)
class JsonDecoder:
    dataclass_decoder: AnyDecoder
    decoders: dict[Any, AnyDecoder] = field(init=False, default_factory=dict)

    def register(
        self,
        cls: Type[_T] | Any,
        decoder: AnyDecoder,
    ) -> None:
        cls_origin = get_origin(cls) or cls
        self.decoders[cls_origin] = decoder

    def decode(
        self,
        cls: Type[_T] | Any,
        value: JsonValue,
    ) -> _T:
        cls_origin = get_origin(cls) or cls
        cls_args = get_args(cls)
        if is_dataclass(cls_origin):
            if isinstance(self.dataclass_decoder, Decoder):
                return cast(
                    _T, self.dataclass_decoder.decode(self, cls_origin, cls_args, value)
                )
            elif callable(self.dataclass_decoder):
                return cast(_T, self.dataclass_decoder(value))
            assert_never(self.dataclass_decoder)
        else:
            decoder = self.decoders.get(cls_origin)
            if decoder is None:
                raise DecodeError(value, cls, f"no decoder for {_type_name(cls)}")
            elif isinstance(decoder, Decoder):
                return cast(_T, decoder.decode(self, cls_origin, cls_args, value))
            elif callable(decoder):
                return cast(_T, decoder(value))
            assert_never(decoder)


_DEFAULT_DECODER: JsonDecoder = JsonDecoder(dataclass_decoder=TaggedObjectDecoder())
_DEFAULT_DECODER.register(type(None), _decode_None)
_DEFAULT_DECODER.register(str, _decode_str)
_DEFAULT_DECODER.register(bool, _decode_bool)
_DEFAULT_DECODER.register(int, _decode_int)
_DEFAULT_DECODER.register(float, _decode_float)
_DEFAULT_DECODER.register(complex, _decode_complex)
_DEFAULT_DECODER.register(fractions.Fraction, FractionDecoder())
_DEFAULT_DECODER.register(tuple, TupleDecoder())
_DEFAULT_DECODER.register(list, ListDecoder())
_DEFAULT_DECODER.register(collections.abc.Sequence, ListDecoder())
_DEFAULT_DECODER.register(collections.abc.MutableSequence, ListDecoder())
_DEFAULT_DECODER.register(dict, DictDecoder())
_DEFAULT_DECODER.register(collections.abc.Mapping, DictDecoder())
_DEFAULT_DECODER.register(collections.abc.MutableMapping, DictDecoder())
_DEFAULT_DECODER.register(Literal, LiteralDecoder())
_DEFAULT_DECODER.register(Union, UnionDecoder())


def decode(cls: Type[_T], value: JsonValue) -> _T:
    return _DEFAULT_DECODER.decode(cls, value)


def _type_name(cls: Any) -> str:
    if isinstance(cls, type):
        return cls.__name__
    else:
        return str(cls)


def _repr(value: Any) -> str:
    value_str = repr(value)
    return value_str[:100]
