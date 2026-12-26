"""Call pure Modelica functions from a compiler-backed Python namespace."""

from __future__ import annotations

import inspect
import json
import math
import operator
import re
from dataclasses import dataclass
from functools import lru_cache
from typing import Any

_NUMERIC_TYPES = {"Real", "Integer", "Boolean"}
_CALL_MODEL = "RumocaPythonFunctionCall"


@dataclass(frozen=True)
class _Default:
    source: str

    def __repr__(self) -> str:
        return self.source


@dataclass(frozen=True)
class _Member:
    name: str
    type: str
    dimensions: tuple[str, ...]
    default: str | None
    description: str

    def declaration(self, name: str | None = None) -> str:
        shape = f"[{', '.join(self.dimensions)}]" if self.dimensions else ""
        return f"{self.type} {name or self.name}{shape}"


def _source_expression(expression: dict, source: bytes) -> str:
    kind, value = next(iter(expression.items()))
    if kind == "Range":
        return ":"
    if kind == "Expression":
        return _source_expression(value, source)
    span = value["span"]
    return source[span["start"]:span["end"]].decode()


def _description(node: dict) -> str:
    return "".join(token["text"] for token in node["description"])


def _member(component: dict, source: bytes) -> dict:
    return {
        "name": component["name"],
        "type": ".".join(token["text"] for token in component["type_name"]["name"]),
        "dimensions": tuple(
            _source_expression(expression, source) for expression in component["shape_expr"]
        ) or tuple(map(str, component["shape"])),
        "default": _source_expression(component["binding"], source) if component["binding"] else None,
        "description": _description(component),
    }


def _literal(value: Any, modelica_type: str) -> str:
    if modelica_type == "Boolean":
        if not isinstance(value, bool):
            raise TypeError("Expected a Boolean")
        return "true" if value else "false"
    if isinstance(value, (bool, str, bytes)):
        raise TypeError(f"Expected {modelica_type}, got {type(value).__name__}")
    if modelica_type == "Integer":
        number = operator.index(value)
        if abs(number) > 2**53:
            raise OverflowError("Integer exceeds the exact range of the numeric runtime")
        return str(number)
    number = float(value)
    if not math.isfinite(number):
        raise ValueError("Expected a finite Real")
    return repr(number)


def _array_literal(array: Any, modelica_type: str) -> str:
    if array.ndim == 0:
        return _literal(array.item(), modelica_type)
    return "{" + ", ".join(_array_literal(item, modelica_type) for item in array) + "}"


def _input_declaration(member: _Member, value: Any, live: dict[str, float] | None) -> str:
    if member.type not in _NUMERIC_TYPES:
        raise NotImplementedError(f"Unsupported Modelica argument type {member.type}")
    if isinstance(value, _Default):
        return f"parameter {member.declaration()} = {value.source};"
    if not member.dimensions:
        scalar = value.item() if getattr(value, "ndim", None) == 0 else value
        literal = _literal(scalar, member.type)
        if live is not None and member.type == "Real":
            live[member.name] = float(literal)
            return f"input Real {member.name};"
        return f"parameter {member.type} {member.name} = {literal};"

    import numpy as np

    array = np.asarray(value)
    if array.ndim != len(member.dimensions) or 0 in array.shape:
        raise ValueError(f"{member.name} needs a nonempty rank-{len(member.dimensions)} array")
    for actual, expected in zip(array.shape, member.dimensions):
        if expected.isdecimal() and actual != int(expected):
            raise ValueError(f"{member.name} expects dimension {expected}, got {actual}")
    shape = ", ".join(map(str, array.shape))
    if live is not None and member.type == "Real":
        for indices, item in np.ndenumerate(array):
            suffix = ",".join(str(index + 1) for index in indices)
            live[f"{member.name}[{suffix}]"] = float(_literal(item.item(), "Real"))
        return f"input Real {member.name}[{shape}];"
    return f"parameter {member.type} {member.name}[{shape}] = {_array_literal(array, member.type)};"


def _output_value(member: _Member, name: str, values: dict[str, float]) -> Any:
    cast = {"Boolean": bool, "Integer": int, "Real": float}[member.type]
    if not member.dimensions:
        return cast(values[name])

    import numpy as np

    elements = {}
    for key, value in values.items():
        match = re.fullmatch(rf"{re.escape(name)}\[([\d, ]+)\]", key)
        if match:
            index = tuple(int(part) - 1 for part in match[1].split(","))
            elements[index] = value
    if not elements:
        raise ValueError(f"No array elements returned for {member.name}")
    shape = tuple(max(axis) + 1 for axis in zip(*elements))
    if len(elements) != math.prod(shape):
        raise ValueError(f"Incomplete array returned for {member.name}")
    result = np.empty(shape, dtype=cast)
    for index, value in elements.items():
        result[index] = cast(value)
    return result


class ModelicaFunction:
    """A public pure function in a loaded Modelica package."""

    def __init__(self, name: str, node: dict, evaluate: Any, live_inputs: bool):
        self.name = name
        self._node = node
        self._evaluate = evaluate
        self._live_inputs = live_inputs
        self._inputs = [_Member(**member) for member in node["inputs"]]
        self._outputs = [_Member(**member) for member in node["outputs"]]
        self.__signature__ = inspect.Signature([
            inspect.Parameter(
                m.name, inspect.Parameter.POSITIONAL_OR_KEYWORD,
                default=_Default(m.default) if m.default is not None else inspect.Parameter.empty,
                annotation=m.declaration(),
            )
            for m in sorted(self._inputs, key=lambda member: member.default is not None)
        ])
        self.__doc__ = node["description"] + "\n\n" + "\n".join(
            f"{member.declaration()}  {member.description}" for member in self._inputs + self._outputs
        )

    def __repr__(self) -> str:
        return f"ModelicaFunction({self.name}{self.__signature__})"

    def __call__(self, *args: Any, **kwargs: Any) -> Any:
        arguments = self.__signature__.bind(*args, **kwargs)
        arguments.apply_defaults()
        live = {} if self._live_inputs else None
        source, outputs = self._wrapper(arguments.arguments, live)
        values = self._evaluate(source, _CALL_MODEL, live)
        if inspect.isawaitable(values):
            async def resolve():
                return self._result(outputs, await values)
            return resolve()
        return self._result(outputs, values)

    def _wrapper(self, arguments: dict[str, Any], live: dict[str, float] | None) -> tuple[str, list[str]]:
        if not self._node["pure"] or not self._outputs:
            raise NotImplementedError("Only pure functions with numeric outputs can be called")
        inputs = [_input_declaration(item, arguments[item.name], live) for item in self._inputs]
        outputs = []
        for index, member in enumerate(self._outputs):
            if member.type not in _NUMERIC_TYPES or ":" in member.dimensions:
                raise NotImplementedError(f"Unsupported Modelica output {member.declaration()}")
            outputs.append(f"rumocaFunctionResult{index}")
        declarations = [
            f"output {member.declaration(name)};"
            for member, name in zip(self._outputs, outputs)
        ]
        targets = outputs[0] if len(outputs) == 1 else "(" + ", ".join(outputs) + ")"
        arguments_code = ", ".join(f"{member.name}={member.name}" for member in self._inputs)
        return "\n".join([
            f"model {_CALL_MODEL}", *inputs, *declarations, "equation",
            f"  {targets} = .{self.name}({arguments_code});",
            f"end {_CALL_MODEL};",
        ]), outputs

    def _result(self, outputs: list[str], values: dict[str, float]) -> Any:
        result = tuple(
            _output_value(member, name, values) for member, name in zip(self._outputs, outputs)
        )
        return result[0] if len(result) == 1 else result


class ModelicaClass:
    """Construct a compiled model from a public Modelica class."""

    def __init__(self, name: str, node: dict, construct: Any):
        self.name = name
        self.__doc__ = node["description"]
        self._construct = construct

    def __call__(self, **parameters: float) -> Any:
        return self._construct(self.name, parameters)

    def __repr__(self) -> str:
        return f"ModelicaClass({self.name!r})"


class ModelicaLibrary:
    """A package exposing its functions, models, and subpackages as attributes."""

    def __init__(self, name: str, catalog: dict, evaluate: Any, construct: Any, *, live_inputs=False):
        self.__name__ = name
        self.__doc__ = catalog[name]["description"]
        self._catalog = catalog
        prefix = name + "."
        self._members = {
            path.removeprefix(prefix) for path in catalog
            if path.startswith(prefix) and "." not in path.removeprefix(prefix)
        }
        self._evaluate = evaluate
        self._construct = construct
        self._live_inputs = live_inputs

    def __dir__(self) -> list[str]:
        return sorted(set(super().__dir__()) | self._members)

    def __getattr__(self, name: str) -> Any:
        if name not in self._members:
            raise AttributeError(f"{self.__name__} has no public member {name!r}")
        path = f"{self.__name__}.{name}"
        node = self._catalog[path]
        if node["kind"] == "package":
            value = ModelicaLibrary(
                path, self._catalog, self._evaluate, self._construct, live_inputs=self._live_inputs,
            )
        elif node["kind"] == "function":
            value = ModelicaFunction(path, node, self._evaluate, self._live_inputs)
        else:
            value = ModelicaClass(path, node, self._construct)
        setattr(self, name, value)
        return value

    def __repr__(self) -> str:
        return f"ModelicaLibrary({self.__name__!r})"


def _catalog_entries(name: str, node: dict, source: bytes):
    kind = node["class_type"].lower()
    if node["is_protected"] or node["partial"] or kind not in {"package", "function", "model", "block"}:
        return
    entry = {"kind": kind, "description": _description(node)}
    if kind == "function":
        components = [component for component in node["components"].values() if not component["is_protected"]]
        entry.update(
            pure=node["pure"],
            inputs=[_member(c, source) for c in components if "Input" in c["causality"]],
            outputs=[_member(c, source) for c in components if "Output" in c["causality"]],
        )
    yield name, entry
    if kind == "package":
        for child, definition in node["classes"].items():
            yield from _catalog_entries(name + "." + child, definition, source)


def from_source(source: str, tree: dict, evaluate: Any, construct: Any) -> ModelicaLibrary:
    packages = [
        (name, node) for name, node in tree["classes"].items() if node["class_type"] == "Package"
    ]
    if len(packages) != 1 or (tree["within"] and tree["within"]["name"]):
        raise ValueError("Declare one top-level Modelica package in the library source")
    name, node = packages[0]
    catalog = dict(_catalog_entries(name, node, source.encode()))
    return ModelicaLibrary(name, catalog, evaluate, construct)


def _native_library(session, package: str, catalog: str) -> ModelicaLibrary:
    @lru_cache(maxsize=32)
    def compile_call(wrapper, name):
        return session.loads(wrapper, model=name, filename="rumoca-python-function-call.mo")

    def evaluate(wrapper, name, live):
        return compile_call(wrapper, name)._function_values(live)

    @lru_cache(maxsize=16)
    def compile_model(name):
        return session.loads("", model=name, filename="rumoca-python-constructor.mo")

    def construct(name, parameters):
        model = compile_model(name)
        return model.with_params(**parameters) if parameters else model

    return ModelicaLibrary(package, json.loads(catalog), evaluate, construct, live_inputs=True)
