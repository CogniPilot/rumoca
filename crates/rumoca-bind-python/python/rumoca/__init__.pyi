"""Type stubs for the first-class Rumoca Python API (see the package docstring).

This stub is the public contract; the runtime objects are PyO3 classes backed
directly by the Rust compiler/solver. Optional numpy/pandas/matplotlib returns
are typed as ``Any`` so the stub never forces those imports.
"""

from __future__ import annotations

from os import PathLike
from pathlib import Path
from typing import Any, Callable, Literal, Mapping, Sequence, TypedDict
from ._library import (
    ModelicaClass as ModelicaClass,
    ModelicaFunction as ModelicaFunction,
    ModelicaLibrary as ModelicaLibrary,
)

from ._magic import (
    load_ipython_extension as load_ipython_extension,
    unload_ipython_extension as unload_ipython_extension,
)

Stage = Literal["ast", "flat", "dae", "solve"]
_SerializableStage = Literal["flat", "dae"]
Solver = Literal["auto", "rk-like", "bdf"] | str
Level = Literal["error", "warning", "note", "help"]
ParamKind = Literal["tunable", "structural"]
# A time-varying input, held zero-order between changes: a constant; a
# ``(times, values)`` table (first value held before ``times[0]``); or a
# callable ``f(t)`` sampled on the output grid. Keys are scalar names (``u[2]``).
Input = float | tuple[Sequence[float], Sequence[float]] | Callable[[float], float]
Pathish = str | Path | PathLike[str]

__all__: Sequence[str]

class ImportFinding:
    @property
    def level(self) -> str: ...
    @property
    def code(self) -> str: ...
    @property
    def element(self) -> str: ...
    @property
    def message(self) -> str: ...
    @property
    def repair(self) -> str: ...

class RobotImport:
    @property
    def name(self) -> str: ...
    @property
    def source(self) -> str: ...
    @property
    def complete(self) -> bool: ...
    @property
    def has_errors(self) -> bool: ...
    @property
    def findings(self) -> list[ImportFinding]: ...
    @property
    def command_joints(self) -> list[str]: ...
    @property
    def sensor_channels(self) -> list[tuple[str, int, int]]: ...
    @property
    def glb(self) -> bytes: ...
    @property
    def thumbnail(self) -> bytes: ...
    def write(self, directory: Pathish) -> Path: ...

def import_mjcf(
    path: Pathish,
    *,
    name: str = ...,
    within: str = ...,
    asset_roots: Sequence[Pathish] | None = ...,
    strict: bool = ...,
    visual_source: Pathish | None = ...,
) -> RobotImport: ...
def import_sdf(
    path: Pathish,
    *,
    name: str = ...,
    within: str = ...,
    asset_roots: Sequence[Pathish] | None = ...,
    strict: bool = ...,
) -> RobotImport: ...
def import_hcdf(
    path: Pathish,
    *,
    name: str = ...,
    within: str = ...,
    asset_roots: Sequence[Pathish] | None = ...,
    strict: bool = ...,
) -> RobotImport: ...

# ── module-level stateless tools ────────────────────────────────────────────
def validate(path: Pathish, *, model: str | None = ...) -> list[Diagnostic]: ...
def validate_source(
    source: str, *, model: str | None = ..., filename: str | None = ...
) -> list[Diagnostic]: ...
def format(src: str, *, filename: str | None = ...) -> str: ...
def version() -> str: ...
def targets() -> list[Target]: ...
def solvers() -> list[SolverInfo]: ...
async def fetch_library(
    name: str, *, cache_dir: str | Path | None = ..., base_url: str | None = ...
) -> str: ...

# ── session ─────────────────────────────────────────────────────────────────
class Session:
    roots: list[str]
    def load_library(self, path: Pathish) -> ModelicaLibrary: ...
    def loads_library(self, source: str) -> ModelicaLibrary: ...
    def __init__(
        self,
        roots: Sequence[str] | None = ...,
        *,
        workspace: str | None = ...,
        numerics: bool = ...,
    ) -> None: ...
    def load(self, path: Pathish, *, model: str | None = ...) -> Model: ...
    def loads(
        self, source: str, *, model: str | None = ..., filename: str | None = ...
    ) -> Model: ...
    @classmethod
    def from_scenario(
        cls, path: Pathish, *, numerics: bool = ...
    ) -> tuple[Session, Model, SimConfig]: ...
    def run_scenario(
        self,
        path: Pathish,
        *,
        overrides: ScenarioOverrides | None = ...,
    ) -> ScenarioResult: ...
    def codegen_file(
        self,
        path: Pathish,
        model: str,
        target: str,
        output: Pathish,
        *,
        roots: Sequence[str] | None = ...,
    ) -> list[str]: ...
    def clear(self) -> None: ...

# ── the hub ─────────────────────────────────────────────────────────────────
class Model:
    name: str
    states: VarView
    algebraics: VarView
    inputs: VarView
    outputs: VarView
    parameters: ParamView
    def summary(self) -> str: ...
    def structure(self) -> StructuralInfo: ...
    def to_dict(self, stage: _SerializableStage = ...) -> dict[str, Any]: ...
    def to_json(self, stage: _SerializableStage = ..., *, pretty: bool = ...) -> str: ...
    def save_json(self, path: Pathish, stage: _SerializableStage = ...) -> None: ...
    def provenance(self) -> list[dict[str, Any]]: ...
    def render(self, target: str) -> str: ...
    def codegen(self, target: str) -> CodegenResult: ...
    def to_casadi(self) -> SolveExport: ...
    def to_jax(self) -> _JaxSolveExport: ...
    def with_params(self, *, recompile: bool = ..., **overrides: float) -> Model: ...
    def with_start(self, **overrides: float) -> Model: ...
    def simulate(
        self,
        t: float | tuple[float, float] | Any = ...,
        *,
        dt: float | None = ...,
        config: SimConfig | None = ...,
        params: Mapping[str, float] | None = ...,
        start: Mapping[str, float] | None = ...,
        inputs: Mapping[str, Input] | None = ...,
    ) -> Result: ...
    def simulate_batch(
        self,
        params: Sequence[Mapping[str, float]],
        t: float | tuple[float, float] | Any = ...,
        *,
        dt: float | None = ...,
        config: SimConfig | None = ...,
        start: Mapping[str, float] | Sequence[Mapping[str, float]] | None = ...,
        inputs: Mapping[str, Input] | Sequence[Mapping[str, Input]] | None = ...,
        workers: int | None = ...,
        return_exceptions: bool = ...,
    ) -> list[Result | SimulationError]: ...
    def objective_gradient(
        self,
        objective: str,
        *,
        state: Mapping[str, float] | None = ...,
        t: float = ...,
        mode: Literal["forward", "adjoint", "reverse"] = ...,
    ) -> GradientResult: ...
    def linearize(
        self, *, at: Mapping[str, float] | None = ..., t: float = ...
    ) -> Linearization: ...
    def __repr__(self) -> str: ...
    def _repr_html_(self) -> str: ...

class SimConfig:
    solver: str | None
    rtol: float | None
    atol: float | None
    dt: float | None
    max_wall_seconds: float | None
    def __init__(
        self,
        *,
        solver: Solver | None = ...,
        rtol: float | None = ...,
        atol: float | None = ...,
        dt: float | None = ...,
        max_wall_seconds: float | None = ...,
    ) -> None: ...

# ── views ───────────────────────────────────────────────────────────────────
class VarView(Sequence[VariableInfo]):
    names: list[str]
    def __getitem__(self, key: str | int) -> VariableInfo: ...  # type: ignore[override]
    def __len__(self) -> int: ...
    def __contains__(self, key: object) -> bool: ...

class ParamView(Sequence[ParameterInfo]):
    names: list[str]
    def __getitem__(self, key: str | int) -> ParameterInfo: ...  # type: ignore[override]
    def __len__(self) -> int: ...
    def __contains__(self, key: object) -> bool: ...

# ── metadata ────────────────────────────────────────────────────────────────
class VariableInfo:
    name: str
    unit: str | None
    quantity: str | None
    min: float | None
    max: float | None
    nominal: float | None
    fixed: bool
    description: str | None
    dims: list[int]

# NOTE: `ParameterInfo` mirrors `VariableInfo`'s fields and adds `value`/`kind`,
# but is a distinct runtime class (not a subclass) — declared standalone so
# `isinstance`/type checks match reality.
class ParameterInfo:
    name: str
    unit: str | None
    quantity: str | None
    min: float | None
    max: float | None
    nominal: float | None
    fixed: bool
    description: str | None
    dims: list[int]
    value: float | None
    kind: ParamKind

class StructuralInfo:
    n_states: int
    n_algebraic: int
    n_outputs: int
    n_equations: int
    n_unknowns: int
    is_balanced: bool
    is_matched: bool
    n_blocks: int
    n_algebraic_loops: int
    largest_algebraic_loop: int

# ── results & exports ───────────────────────────────────────────────────────
class Result:
    model: str
    time: Any
    names: list[str]
    termination: str | None
    metrics: dict[str, Any]
    def __getitem__(self, name: str) -> Any: ...
    def __len__(self) -> int: ...
    def __contains__(self, name: object) -> bool: ...
    def to_numpy(self, names: Sequence[str] | None = ...) -> Any: ...
    def to_dataframe(self) -> Any: ...
    def to_dict(self) -> dict[str, Any]: ...
    def to_json(self, *, pretty: bool = ...) -> str: ...
    def plot(self, *names: str, ax: Any = ...) -> Any: ...
    def __repr__(self) -> str: ...

ScenarioMode = Literal["as_fast_as_possible", "realtime", "lockstep"]
class ScenarioOverrides(TypedDict, total=False):
    t_end: float
    dt: float
    solver: str
    mode: ScenarioMode
    schedule: ScenarioMode
    output: Pathish
    output_path: Pathish
    output_dir: Pathish
    debug_log_path: Pathish
    log_path: Pathish

class ScenarioResult:
    task: Literal["simulate", "codegen"]
    status: str
    model: str | None
    schedule: str | None
    output_paths: list[str]
    termination: str | None
    diagnostics: list[Diagnostic]
    metrics: dict[str, Any]
    result: Result | None
    codegen: CodegenResult | None
    def to_dict(self) -> dict[str, Any]: ...
    def __repr__(self) -> str: ...

class Linearization:
    model: str
    t: float
    states: list[str]
    inputs: list[str]
    outputs: list[str]
    state_values: list[float]
    input_values: list[float]
    A: list[list[float]]
    B: list[list[float]]
    C: list[list[float]]
    D: list[list[float]]

class GradientResult:
    model: str
    objective: str
    mode: str
    t: float
    names: list[str]
    def keys(self) -> list[str]: ...
    def __getitem__(self, name: str) -> float: ...
    def __len__(self) -> int: ...
    def __contains__(self, name: object) -> bool: ...
    def to_dict(self) -> dict[str, float]: ...
    def to_numpy(self) -> Any: ...
    def to_series(self) -> Any: ...
    def __repr__(self) -> str: ...
    def _repr_html_(self) -> str: ...

class GeneratedFile:
    path: str
    content: str

class CodegenResult:
    target: str
    files: list[GeneratedFile]
    paths: list[str]
    def __iter__(self) -> Any: ...
    def __len__(self) -> int: ...
    def save_all(self, out: Pathish) -> list[str]: ...

# ── targets / solvers ───────────────────────────────────────────────────────
class Target:
    id: str
    ir: Stage | Literal["fmi", "algorithm-code", "algorithm-block"]
    description: str | None
    capabilities: dict[str, Any]

class SolverInfo:
    id: str
    family: Literal["explicit", "implicit"]
    available: bool

# ── live checked-Solve exports ──────────────────────────────────────────────
class SolveExport:
    name: str
    target: str
    module: Any
    rhs: Any
    state_names: list[str]
    input_names: list[str]
    parameter_names: list[str]
    default_states: list[float | None]
    default_parameters: list[float | None]
    n_states: int
    n_inputs: int
    n_parameters: int

# Only the JAX builder attaches the checked call and ABI metadata.
class _JaxSolveExport(SolveExport):
    rhs_abi: Literal["array-v1", "checked-status-v1"]
    rhs_requires_status: bool
    rhs_checked: Callable[[Any, Any, Any, Any], tuple[Any, Any]]
    rhs_unchecked_math: Callable[[Any, Any, Any, Any], Any]
    rhs_eager: Callable[[Any, Any, Any, Any], Any]

# ── diagnostics & errors ────────────────────────────────────────────────────
class Diagnostic:
    rule: str | None
    level: Level
    message: str
    file: str | None
    line: int | None
    column: int | None
    suggestion: str | None

class RumocaError(Exception):
    diagnostics: list[Diagnostic]

class ParseError(RumocaError): ...
class CompileError(RumocaError): ...
class SimulationError(RumocaError): ...
class StructuralParamError(RumocaError): ...
