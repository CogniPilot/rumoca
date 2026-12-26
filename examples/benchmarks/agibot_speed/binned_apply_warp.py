"""Generate and deploy the binned reduction publication on captured Warp buffers."""

import argparse
from contextlib import ExitStack, contextmanager
import ctypes as ct
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch

import warp as wp
from warp._src import build, context

from cuda_replay import Kernel, check_cuda, emit_resident_operators
from reference import check_gpu_versions


SOURCE = Path(__file__).resolve().parent
ENTRIES = ("scalar", "component")
THREADS = 256


def export(args):
    args.output.mkdir()
    round_args = SimpleNamespace(compiler=args.compiler, msl=args.msl, output=args.output / "wide")
    _, wide = emit_resident_operators(
        round_args, SOURCE / "WarpBinnedRound.mo", "warp-binned-round", "RMC_BINNED",
        [("ROUND", [("real", []), ("real", [3]), ("real", [3]), ("real", [3]), ("integer", [])], [])],
        call_precision="f64",
    )
    publish_args = SimpleNamespace(compiler=args.compiler, msl=args.msl, output=args.output / "single")
    generated, single = emit_resident_operators(
        publish_args, SOURCE / "WarpBinnedApply.mo", "warp-binned-publish", "RMC_BINNED",
        [("APPLY", [("real", []), ("real", [])], []),
         ("PREPARE", [("real", [3]), ("integer", [])], [6])],
    )
    source = generated / "binned_apply_warp.cu"
    source.write_text(
        "#ifndef NULL\n#define NULL nullptr\n#endif\n"
        + "namespace wide {\n" + wide + "\n}\n#undef RMC_FMI_CALL_REAL_BITS\n"
        + single + "\n" + (SOURCE.parents[2] / "crates/rumoca-exec-cuda/fixtures/scatter" / source.name).read_text()
    )
    cubin = source.with_suffix(".cubin")
    build.build_cuda(str(source), 86, str(cubin), pch_dir=context.runtime.get_nvrtc_pch_dir(), fuse_fp=False)
    return cubin


class KernelParams(ct.Structure):
    """CUDA_KERNEL_NODE_PARAMS_v2 for the pinned driver API."""

    _fields_ = [
        ("func", ct.c_void_p),
        ("grid_x", ct.c_uint), ("grid_y", ct.c_uint), ("grid_z", ct.c_uint),
        ("block_x", ct.c_uint), ("block_y", ct.c_uint), ("block_z", ct.c_uint),
        ("shared", ct.c_uint),
        ("args", ct.POINTER(ct.c_void_p)), ("extra", ct.POINTER(ct.c_void_p)),
        ("kernel", ct.c_void_p), ("context", ct.c_void_p),
    ]


def kernel_nodes(driver, graph):
    count = ct.c_size_t()
    check_cuda(driver.cuGraphGetNodes(graph, None, ct.byref(count)), "read CUDA graph size")
    nodes = (ct.c_void_p * count.value)()
    check_cuda(driver.cuGraphGetNodes(graph, nodes, ct.byref(count)), "read CUDA graph nodes")
    for node in nodes:
        kind = ct.c_int()
        check_cuda(driver.cuGraphNodeGetType(node, ct.byref(kind)), "read CUDA graph node type")
        if kind.value != 0:  # CU_GRAPH_NODE_TYPE_KERNEL
            continue
        params = KernelParams()
        check_cuda(driver.cuGraphKernelNodeGetParams_v2(node, ct.byref(params)), "read CUDA kernel parameters")
        name = ct.c_char_p()
        if params.func:
            check_cuda(driver.cuFuncGetName(ct.byref(name), params.func), "read CUDA function name")
        else:
            check_cuda(driver.cuKernelGetName(ct.byref(name), params.kernel), "read CUDA kernel name")
        yield node, params, name.value.decode()


def bind_driver(driver):
    signatures = {
        "cuGraphGetNodes": (ct.c_void_p, ct.POINTER(ct.c_void_p), ct.POINTER(ct.c_size_t)),
        "cuGraphNodeGetType": (ct.c_void_p, ct.POINTER(ct.c_int)),
        "cuGraphKernelNodeGetParams_v2": (ct.c_void_p, ct.POINTER(KernelParams)),
        "cuGraphKernelNodeSetParams_v2": (ct.c_void_p, ct.POINTER(KernelParams)),
        "cuFuncGetName": (ct.POINTER(ct.c_char_p), ct.c_void_p),
        "cuKernelGetName": (ct.POINTER(ct.c_char_p), ct.c_void_p),
    }
    for name, types in signatures.items():
        function = getattr(driver, name)
        function.argtypes = types
        function.restype = ct.c_int


class BinnedApplyStage:
    def __init__(self, cubin, reduce_cubin=None, readelf="readelf"):
        self.kernel = Kernel(cubin, "rumoca_apply_binned_float_scalar")
        self.driver = self.kernel.driver
        bind_driver(self.driver)
        self.functions = {
            f"apply_binned_float_{shape}_kernel": self.kernel.entry(f"rumoca_apply_binned_float_{shape}")
            for shape in ENTRIES
        }
        self.replacements = 0
        self.reduction = None
        if reduce_cubin is not None:
            from binned_reduce_warp import BinnedReduceStage

            try:
                self.reduction = BinnedReduceStage(reduce_cubin, readelf)
            except BaseException:
                self.kernel.close()
                raise

    @contextmanager
    def capture_branches(self):
        """Retain the conditional graph handles Warp fills in during capture."""
        core = context.runtime.core
        branches = []

        def observe(original, output_slots):
            def insert(*args):
                success = original(*args)
                if success:
                    for slot in output_slots:
                        if args[slot] is not None:
                            branches.append(ct.cast(args[slot], ct.POINTER(ct.c_void_p)).contents.value)
                return success
            return insert

        with ExitStack() as stack:
            for name, output_slots in (
                ("wp_cuda_graph_insert_if_else", (5, 6)),
                ("wp_cuda_graph_insert_while", (5,)),
            ):
                stack.enter_context(patch.object(core, name, observe(getattr(core, name), output_slots)))
            yield branches

    def replace(self, graph, branches=()):
        if graph.graph_exec is not None:
            raise RuntimeError("Binned publication must be replaced before graph instantiation")
        self.replacements = 0
        for handle in dict.fromkeys((graph.graph.value, *branches)):
            if handle is None:
                continue
            for node, params, name in kernel_nodes(self.driver, handle):
                function = next((entry for symbol, entry in self.functions.items() if symbol in name), None)
                if function is None:
                    continue
                if (params.grid_y, params.grid_z, params.block_x, params.block_y, params.block_z, params.shared) != (
                    1, 1, THREADS, 1, 1, 0,
                ):
                    raise RuntimeError("Unexpected Warp binned publication launch")
                params.func = function.value
                params.kernel = None
                params.context = None
                check_cuda(self.driver.cuGraphKernelNodeSetParams_v2(node, ct.byref(params)),
                           "replace Warp binned publication")
                self.replacements += 1
        if not self.replacements:
            raise RuntimeError("No Warp binned publication kernels found in the captured graph")
        if self.reduction is not None:
            self.reduction.replace(graph, branches)
            if self.reduction.replacements != self.replacements:
                raise RuntimeError("Binned reduction and publication launch counts differ")

    @property
    def reduction_replacements(self):
        return self.reduction.replacements if self.reduction is not None else 0

    @property
    def record_index_replacements(self):
        return self.reduction.record_index_replacements if self.reduction is not None else 0

    @property
    def counter_prefix_replacements(self):
        return self.reduction.counter_prefix_replacements if self.reduction is not None else 0

    @property
    def counter_replacements(self):
        return self.reduction.counter_replacements if self.reduction is not None else {}

    def close(self):
        if self.reduction is not None:
            self.reduction.close()
        self.kernel.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    check_gpu_versions()
    with wp.ScopedDevice("cuda:0"):
        print(export(args))


if __name__ == "__main__":
    main()
