# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
# Deployment follows NVIDIA Warp 1.20.1. See NOTICE for attribution.

"""Build the pinned CUB reduction schedule with Modelica accumulator operators."""

import argparse
import ctypes as ct
from pathlib import Path
import subprocess
from types import SimpleNamespace

import warp as wp

from binned_apply_warp import bind_driver, kernel_nodes
from cuda_replay import Kernel, check_cuda, emit_cuda, emit_resident_operators
from reference import check_gpu_versions


SOURCE = Path(__file__).resolve().parent
THREADS = 128
SCATTER_THREADS = 256
KINDS = {"scalar": "FloatToBinnedAccumulator", "component": "ComponentToBinnedAccumulator"}
COUNTER_ENTRIES = (
    "make_counter_prefix_states_kernel",
    "scatter_counter_prefixes_kernel",
    "writeback_counter_totals_kernel",
    "validate_counter_replay_kernel",
)


def replace_once(source, before, after):
    if source.count(before) != 1:
        raise RuntimeError(f"Unexpected Warp 1.20.1 reduction source near {before.strip()}")
    return source.replace(before, after)


def counter_source(native):
    for before, after in (
        ("return static_cast<int>(static_cast<uint64_t>(key) >> 32);", "return RMC_SCATTER_DESTINATION(key);"),
        ("indices[tid] = tid;", "indices[tid] = RMC_RECORD_INDEX(tid);"),
        ("value += counter_bases[dest];",
         "value = static_cast<int>(RMC_COUNTER_ADD(int64_t(value), int64_t(counter_bases[dest])));"),
        ("prefixes[original_slot] = inclusive - value;",
         "prefixes[original_slot] = static_cast<int>(RMC_COUNTER_SUBTRACT(int64_t(inclusive), int64_t(value)));"),
        ("if (expected == replayed)", "if (RMC_COUNTER_MATCH(expected, replayed))"),
    ):
        native = replace_once(native, before, after)
    bounds = "if (dest >= 0 && dest < counter_size)"
    if native.count(bounds) != 2:
        raise RuntimeError("Unexpected Warp counter destination guards")
    native = native.replace(bounds, "if (RMC_COUNTER_IN_BOUNDS(dest, counter_size))")
    for name in ("init_record_indices_kernel", *COUNTER_ENTRIES):
        native = native.replace(name, "rumoca_" + name)
    return native


def reduction_source(native, operators, integer_source=None):
    include = "#include <thrust/iterator/transform_iterator.h>"
    native = replace_once(native, include, include + '\nstatic_assert(CUB_VERSION == 300403, "Expected CUB 3.4.3");\n' + operators)
    for value in ("value", "values[static_cast<int64_t>(record_index) * components + component]"):
        host = f"        accum.add({value});"
        device = f"""#if defined(__CUDA_ARCH__)
        float packed[6];
        rumoca_binned::deposit({value}, packed);
        for (int i = 0; i < 3; ++i) {{
            accum.primary[i] = packed[i];
            accum.carry[i] = packed[i + 3];
        }}
#else
{host}
#endif"""
        native = replace_once(native, host, device)
    # Pass complete accumulator values at the device call boundary so the
    # scan can keep its operands in registers.
    original = """    __host__ __device__ BinnedFloatAccumulator
    operator()(const BinnedFloatAccumulator& a, const BinnedFloatAccumulator& b) const"""
    outlined = """    __host__ __device__ __noinline__ BinnedFloatAccumulator
    operator()(const BinnedFloatAccumulator a, const BinnedFloatAccumulator b) const"""
    native = replace_once(native, original, outlined)
    host = """        BinnedFloatAccumulator result = a;
        result.add(b);
        return result;"""
    device = f"""#if defined(__CUDA_ARCH__)
        const float left[6] = {{a.primary[0], a.primary[1], a.primary[2], a.carry[0], a.carry[1], a.carry[2]}};
        const float right[6] = {{b.primary[0], b.primary[1], b.primary[2], b.carry[0], b.carry[1], b.carry[2]}};
        float packed[6];
        rumoca_binned::merge(left, right, packed);
        BinnedFloatAccumulator result;
        for (int i = 0; i < 3; ++i) {{
            result.primary[i] = packed[i];
            result.carry[i] = packed[i + 3];
        }}
        return result;
#else
{host}
#endif"""
    native = replace_once(native, host, device)
    if integer_source is not None:
        native = replace_once(native, include, include + "\n" + integer_source)
        native = counter_source(native)
        prefix = """        if (a.dest == b.dest) {
            return CounterPrefixState { b.dest, a.sum + b.sum };
        }
        return b;"""
        # Keep the scan's complete right operand on the nonmatching branch.
        generated = """        if (RMC_COUNTER_MATCH(a.dest, b.dest)) {
            return CounterPrefixState { b.dest, static_cast<int>(RMC_COUNTER_ADD(int64_t(a.sum), int64_t(b.sum))) };
        }
        return b;"""
        native = replace_once(native, prefix, generated).replace("CounterPrefixOp", "RumocaCounterPrefixOp")
    return native


def emit_scatter_integers(args):
    fixture = SOURCE / "WarpScatterIntegers.mo"
    expressions = (SOURCE / "warp_value_expressions.jinja").read_text()
    template = (SOURCE / "warp_scatter_integers.cuh.jinja").read_text()
    integer_args = SimpleNamespace(compiler=args.compiler, msl=args.msl, output=args.output / "integers")
    integer_args.output.mkdir()
    generated = emit_cuda(integer_args, fixture, "warp-scatter-integers", {"scatter_integers.cuh": expressions + template},
                          integer_deployment="word")
    return (generated / "scatter_integers.cuh").read_text()


def emit_operators(args):
    def owner_args(name):
        return SimpleNamespace(compiler=args.compiler, msl=args.msl, output=args.output / name)

    _, encoding = emit_resident_operators(
        owner_args("encoding"), SOURCE / "WarpBinnedEncoding.mo", "warp-binned-encoding", "RMC_BINNED",
        [("ODD", [("integer", [])], []), ("NORMALIZE", [("integer", [])], [2])], result_kind="integer",
    )
    _, reduce = emit_resident_operators(
        owner_args("reduce"), SOURCE / "WarpBinnedReduce.mo", "warp-binned-reduce", "RMC_BINNED",
        [
            ("INIT", [("real", []), ("integer", []), ("integer", [])], [6]),
            ("LANE", [("real", [])] * 4, [2]),
            ("FINISH", [("real", []), ("real", [2]), ("real", []), ("real", [3]), ("integer", [])], [7]),
            ("MERGE", [("real", [6]), ("real", [6]), ("integer", []), ("integer", [])], [7]),
            ("CARRY", [("real", []), ("integer", [])], []),
        ],
        predicate_owners=("FINISH", "MERGE"),
    )
    bridge = (SOURCE.parents[2] / "crates/rumoca-exec-cuda/fixtures/scatter/binned_reduce_operators.cuh").read_text()
    return "namespace rumoca_binned {\nnamespace word {\n" + encoding + "\n}\n" + reduce + "\n" + bridge + "\n}\n"


def export(args):
    version = subprocess.run([args.nvcc, "--version"], text=True, capture_output=True, check=True).stdout
    if "V13.4.92" not in version:
        raise RuntimeError("Expected CUDA 13.4.92 for the pinned Warp 1.20.1 deployment")
    args.output.mkdir()
    warp_native = Path(wp.__file__).resolve().parent / "native"
    stock = warp_native / "deterministic.cu"
    generated = args.output / stock.name
    generated.write_text(reduction_source(stock.read_text(), emit_operators(args), emit_scatter_integers(args)))
    cubin = generated.with_suffix(".cubin")
    subprocess.run([
        args.nvcc, "-arch=sm_86", "--std=c++17", "-O3", "--cubin", "-DWP_ENABLE_CUDA=1",
        "-DWP_ENABLE_CUTLASS=0", "-I", str(warp_native), str(generated), "-o", str(cubin),
    ], check=True)
    return cubin


def reduce_kind(symbol):
    if symbol.startswith("_ZN3cub") and "DeviceReduceByKeyKernel" in symbol and "BinnedAccumulatorAddOp" in symbol:
        return next((kind for kind, iterator in KINDS.items() if iterator in symbol), None)
    return None


def counter_entry(symbol, *, generated=False):
    prefix = "rumoca_" if generated else ""
    return next((entry for entry in COUNTER_ENTRIES if prefix + entry in symbol), None)


class BinnedReduceStage:
    def __init__(self, cubin, readelf="readelf"):
        listing = subprocess.run([readelf, "-Ws", str(cubin)], check=True, capture_output=True, text=True).stdout
        symbols = {}
        index_symbol = None
        prefix_symbol = None
        counter_symbols = {}
        for line in listing.splitlines():
            if " FUNC " not in line:
                continue
            symbol = line.split()[-1]
            if "rumoca_init_record_indices_kernel" in symbol:
                if index_symbol is not None:
                    raise RuntimeError(f"Multiple binned record index entries in {cubin}")
                index_symbol = symbol
                continue
            if symbol.startswith("_ZN3cub") and "DeviceScanKernel" in symbol and "RumocaCounterPrefixOp" in symbol:
                if prefix_symbol is not None:
                    raise RuntimeError(f"Multiple counter prefix entries in {cubin}")
                prefix_symbol = symbol
                continue
            counter = counter_entry(symbol, generated=True)
            if counter is not None:
                if counter in counter_symbols:
                    raise RuntimeError(f"Multiple binned {counter} entries in {cubin}")
                counter_symbols[counter] = symbol
                continue
            kind = reduce_kind(symbol)
            if kind is None:
                continue
            if kind in symbols:
                raise RuntimeError(f"Multiple binned {kind} entries in {cubin}")
            symbols[kind] = symbol
        if symbols.keys() != KINDS.keys():
            raise RuntimeError(f"Expected both CUB binned kernel entries in {cubin}")
        self.kernel = Kernel(cubin, symbols["scalar"])
        self.driver = self.kernel.driver
        bind_driver(self.driver)
        self.functions = {kind: self.kernel.entry(symbol) for kind, symbol in symbols.items()}
        self.record_index = self.kernel.entry(index_symbol) if index_symbol is not None else None
        self.counter_prefix = self.kernel.entry(prefix_symbol) if prefix_symbol is not None else None
        self.counters = {entry: self.kernel.entry(symbol) for entry, symbol in counter_symbols.items()}
        self.replacements = 0
        self.record_index_replacements = 0
        self.counter_prefix_replacements = 0
        self.counter_replacements = dict.fromkeys(self.counters, 0)

    def replace(self, graph, branches=()):
        if graph.graph_exec is not None:
            raise RuntimeError("Binned reduction must be replaced before graph instantiation")
        self.replacements = 0
        self.record_index_replacements = 0
        self.counter_prefix_replacements = 0
        self.counter_replacements = dict.fromkeys(self.counters, 0)
        for handle in dict.fromkeys((graph.graph.value, *branches)):
            if handle is None:
                continue
            for node, params, name in kernel_nodes(self.driver, handle):
                if self.record_index is not None and "init_record_indices_kernel" in name:
                    function, threads = self.record_index, SCATTER_THREADS
                    self.record_index_replacements += 1
                elif self.counter_prefix is not None and "DeviceScanKernel" in name and "CounterPrefixOp" in name:
                    function, threads = self.counter_prefix, THREADS
                    self.counter_prefix_replacements += 1
                elif (counter := counter_entry(name)) in self.counters:
                    function, threads = self.counters[counter], SCATTER_THREADS
                    self.counter_replacements[counter] += 1
                elif (kind := reduce_kind(name)) is not None:
                    function, threads = self.functions[kind], THREADS
                    self.replacements += 1
                else:
                    continue
                if (params.grid_y, params.grid_z, params.block_x, params.block_y, params.block_z, params.shared) != (
                    1, 1, threads, 1, 1, 0,
                ) or not params.args:
                    raise RuntimeError(f"Unexpected Warp binned launch for {name}")
                params.func = function.value
                params.kernel = None
                params.context = None
                check_cuda(self.driver.cuGraphKernelNodeSetParams_v2(node, ct.byref(params)),
                           "replace Warp binned scatter kernel")
        if not self.replacements:
            raise RuntimeError("No Warp binned reduce-by-key launches in the captured graph")

    def close(self):
        self.kernel.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--nvcc", default="nvcc")
    args = parser.parse_args()
    check_gpu_versions()
    print(export(args))


if __name__ == "__main__":
    main()
