"""Load Rumoca-generated CUDA entries in the active Warp context."""

import ctypes as ct
import json
from math import ceil, prod
from pathlib import Path
import shutil
import subprocess

import numpy as np
import warp as wp
from warp._src import build, context


def emit_cuda(args, fixture, name, artifacts, extra_manifest="", *, integer_deployment="wide",
              call_precision="f32"):
    root = Path(__file__).resolve().parents[3]
    target = args.output / "target"
    shutil.copytree(root / "crates/rumoca-phase-codegen/src/templates/cuda-ode", target)
    manifest_path = target / "target.toml"
    manifest = manifest_path.read_text()
    if call_precision == "f32":
        manifest = manifest.replace('ir = "solve"', 'ir = "solve"\ncall_precision = "f32"')
        manifest = manifest.replace('dtypes = ["f64"]', 'dtypes = ["f64", "f32"]')
        manifest += f"""

[specialization]
schema_version = 2
name = "{name}"
layout = "dense-host-v1"
device_arithmetic = "nvptx-f32"
integer_deployment = "{integer_deployment}"
admits_nested_map_frames = false
max_call_partition_operations = 256
local_budget_bytes = 4096
max_unrolled_operations = 1024
max_unrolled_passes = 32
"""
    elif call_precision != "f64":
        raise ValueError(f"Unexpected call precision {call_precision!r}")
    for filename, template in artifacts.items():
        template_name = filename + ".jinja"
        (target / template_name).write_text(template)
        manifest += f'\n[[files]]\npath = "{filename}"\ntemplate = "{template_name}"\n'
    manifest_path.write_text(manifest + extra_manifest)
    generated = args.output / "generated"
    subprocess.run([
        str(args.compiler), "--cache-dir", str(args.output / "cache"),
        "compile", str(fixture), "--model", fixture.stem,
        "--source-root", str(root / "modelica/Rumoca"), "--source-root", str(args.msl),
        "--target", str(target), "-o", str(generated),
    ], check=True)
    return generated


def export_cuda(args, fixture, name, artifacts, extra_manifest="", ptxas_options=()):
    generated = emit_cuda(args, fixture, name, artifacts, extra_manifest)
    cubin = generated / f"{fixture.stem}.cubin"
    subprocess.run([
        args.nvcc, f"-arch=sm_{args.sm}", "-O3", "--fmad=false", "--cubin",
        *ptxas_options,
        str(generated / f"{fixture.stem}_ode.cu"), "-o", str(cubin),
    ], check=True)
    return cubin


def is_scalar_binary_owner(owner, operator):
    operations = [entry["operation"] for entry in owner["body"]["operations"]]
    if [entry["operation"] for entry in operations] != ["load", "load", "binary", "store"]:
        return False
    left, right, arithmetic, result = operations
    return (left["slot"] == 0 and right["slot"] == 1 and arithmetic["operator"] == operator
            and (arithmetic["lhs"], arithmetic["rhs"]) == (left["destination"], right["destination"])
            and result["slot"] == 2 and result["source"] == arithmetic["destination"])


def emit_resident_operators(args, fixture, target_name, prefix, signatures, result_kind="real",
                            predicate_owners=(), scalar_binary_operators=None, extra_artifacts=None,
                            call_precision="f32"):
    """Render and bind inline CUDA entry points for checked Modelica owners."""
    scalar_binary_operators = scalar_binary_operators or {}
    args.output = args.output.resolve()
    args.output.mkdir()
    shared = Path(__file__).resolve().parents[3] / "crates/rumoca-exec-cuda/templates/newton"
    operators = (shared / "resident_operators.cuh.jinja").read_text()
    generated = emit_cuda(
        args, fixture, target_name,
        {"operators.json": '{{ typed_pure_calls.owners|tojson }}', "resident_operators.cuh": operators}
        | (extra_artifacts or {}),
        call_precision=call_precision,
    )
    owners = json.loads((generated / "operators.json").read_text())
    definitions = []
    real_format = {"f32": "binary32", "f64": "binary64"}[call_precision]
    real = {"kind": "real", "profile": {"format": real_format}}
    if result_kind == "real":
        result = real
    elif result_kind == "integer":
        result = {"kind": "integer", "profile": {"minimum": -(1 << 63), "maximum": (1 << 63) - 1}}
    else:
        result = {"kind": result_kind}
    for name, inputs, output in signatures:
        operator = scalar_binary_operators.get(name)
        matches = []
        for entry in owners:
            if entry.get("symbol") or [(slot["scalar"]["kind"], slot["dimensions"])
                                        for slot in entry["inputs"]] != inputs:
                continue
            if name not in predicate_owners and len(entry["outputs"]) != 1:
                continue
            results = [slot for slot in entry["outputs"] if slot["role"]["kind"] == "result"]
            if (len(results) == 1 and results[0]["value_type"]["dimensions"] == output
                    and results[0]["value_type"]["scalar"] == result
                    and (operator is None or is_scalar_binary_owner(entry, operator))):
                matches.append(entry)
        if len(matches) != 1:
            raise RuntimeError(f"Expected one resident Modelica owner for {name}, found {len(matches)}")
        owner, = matches
        if any(slot["scalar"] != real for slot in owner["inputs"] if slot["scalar"]["kind"] == "real"):
            raise RuntimeError(f"Expected {real_format} real inputs for {name}")
        value, *predicates = owner["outputs"]
        if value["role"]["kind"] != "result" or value["value_type"]["scalar"] != result:
            raise RuntimeError(f"Unexpected result type for {name}")
        if predicates and any(
            slot["role"]["kind"] != "assertion_predicate"
            or slot["value_type"]["scalar"]["kind"] != "boolean"
            or slot["value_type"]["dimensions"] for slot in predicates
        ):
            raise RuntimeError(f"Unsupported additional outputs for {name}")
        definitions.append(f'#define {prefix}_{name} rumoca_pure_{owner["id"]}')
        if name in predicate_owners:
            definitions.append(f"#define {prefix}_{name}_PREDICATES {len(predicates)}")
    return generated, (generated / "resident_operators.cuh").read_text() + "\n" + "\n".join(definitions)


def export_resident_operators(args, fixture, target_name, schedule, prefix, signatures, sm, result_kind="real"):
    generated, operators = emit_resident_operators(args, fixture, target_name, prefix, signatures, result_kind)
    source = generated / schedule.name
    source.write_text(operators + "\n" + schedule.read_text())
    cubin = source.with_suffix(".cubin")
    build.build_cuda(str(source), sm, str(cubin), pch_dir=context.runtime.get_nvrtc_pch_dir(), fuse_fp=False)
    return cubin


def resident_call_preamble(preamble, prefix):
    """Bind the native call frame for resident owners and previously exported owners."""
    return preamble + f"""
#ifdef {prefix}_WORK
#define {prefix}_FRAME alignas(8) unsigned char workspace[{prefix}_WORK];
#define {prefix}_FRAME_ARG , workspace
#else
#define {prefix}_FRAME
#define {prefix}_FRAME_ARG
#endif
"""


def check_cuda(result, operation):
    if result:
        raise RuntimeError(f"{operation} failed with CUDA status {result}")


def write_graph_dot(graph, path):
    driver = ct.CDLL("libcuda.so.1")
    driver.cuGraphDebugDotPrint.argtypes = (ct.c_void_p, ct.c_char_p, ct.c_uint)
    # Verbose CUDA DOT includes kernel launch parameters and child graphs.
    check_cuda(driver.cuGraphDebugDotPrint(graph.graph, bytes(path), 1), f"export CUDA graph to {path}")


class Kernel:
    def __init__(self, cubin, name):
        self.driver = ct.CDLL("libcuda.so.1")
        self.module = ct.c_void_p()
        self.function = ct.c_void_p()
        check_cuda(self.driver.cuModuleLoad(ct.byref(self.module), bytes(cubin)), "load CUDA module")
        self.function = self.entry(name)

    def entry(self, name):
        function = ct.c_void_p()
        check_cuda(self.driver.cuModuleGetFunction(
            ct.byref(function), self.module, name.encode(),
        ), f"bind CUDA entry {name}")
        return function

    def launch(self, launch, arguments, function=None, shared_bytes=0):
        pointers = (ct.c_void_p * len(arguments))(*(ct.addressof(arg) for arg in arguments))
        grid = [launch[f"grid{axis}"] for axis in "XYZ"]
        block = [launch[f"block{axis}"] for axis in "XYZ"]
        check_cuda(self.driver.cuLaunchKernel(
            self.function if function is None else function, *grid, *block, shared_bytes,
            ct.c_void_p(wp.get_stream().cuda_stream), pointers, None,
        ), "launch CUDA entry")

    def close(self):
        check_cuda(self.driver.cuModuleUnload(self.module), "unload CUDA module")

    def resources(self, function=None):
        attributes = {"static_shared_bytes": 1, "local_bytes_per_thread": 3, "registers_per_thread": 4}
        resources = {}
        for name, attribute in attributes.items():
            value = ct.c_int()
            check_cuda(
                self.driver.cuFuncGetAttribute(ct.byref(value), attribute, self.function if function is None else function),
                f"read kernel {name}",
            )
            resources[name] = value.value
        return resources


def slot_range(layout, name, kind, size):
    if prod(layout["shapes"].get(name, ())) != size:
        raise RuntimeError(f"Unexpected shape for {name}")
    start = layout["bindings"][name][kind]["index"]
    return slice(start, start + size)


def dimensions(blocks, threads):
    return dict(gridX=blocks, gridY=1, gridZ=1, blockX=threads, blockY=1, blockZ=1)


def resident_launch_geometry(report, worlds, name, shape, threads):
    matches = [node for node in report["kernel_launches"]
               if node["kernel"].removesuffix("_cuda_kernel_forward").rsplit("_", 1)[0] == name]
    count = prod(shape)
    baseline = dimensions(ceil(report["worlds"] * count / threads), threads)
    if not matches or any(any(node[key] != value for key, value in baseline.items())
                          or node["dynamicSharedMemory"] for node in matches):
        raise RuntimeError(f"Unexpected Warp deployment for {name}")
    return dimensions(ceil(worlds * count / threads), threads)


class ClockSolver:
    """Run clock lanes with checked starts and explicit finite input overrides."""

    def __init__(self, cubin, fixture, inputs, description, threads=32):
        worlds = len(inputs)
        width = max(1, description["layout"]["y_scalars"])
        self.p = wp.empty(inputs.shape, dtype=wp.float64)
        self.y = wp.zeros((worlds, width), dtype=wp.float64)
        self.status = wp.empty(worlds, dtype=wp.int32)
        self.kernel = Kernel(cubin, fixture + "_clock_tick_batch")
        self.dimensions = dimensions((worlds + threads - 1) // threads, threads)
        self.arguments = [
            ct.c_double(0), *(ct.c_uint64(array.ptr) for array in (self.y, self.p, self.status)),
            *(ct.c_int(value) for value in (width, self.p.shape[1], worlds)),
        ]
        starts = self.kernel.entry(fixture + "_load_starts_batch")
        self.kernel.launch(
            self.dimensions,
            [ct.c_uint64(self.y.ptr), ct.c_uint64(self.p.ptr), *self.arguments[-3:]],
            function=starts,
        )
        parameters = self.p.numpy()
        np.copyto(parameters, inputs, where=~np.isnan(inputs))
        wp.copy(self.p, wp.array(parameters, dtype=wp.float64))
        size = description["workspace_bytes"]
        self.workspace = wp.empty(worlds * size, dtype=wp.uint8) if size else None
        if self.workspace is not None:
            attach = self.kernel.entry(fixture + "_typed_workspace_attach")
            self.kernel.launch(dimensions(1, 1), [ct.c_uint64(self.workspace.ptr)], function=attach)

    def run(self):
        self.kernel.launch(self.dimensions, self.arguments)

    def close(self):
        wp.synchronize()
        self.kernel.close()
