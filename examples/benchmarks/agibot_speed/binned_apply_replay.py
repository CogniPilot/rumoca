"""Check generated binned publication on the native CUDA sort/reduce buffers."""

import argparse
import ctypes as ct
from pathlib import Path
from statistics import median

import numpy as np
import warp as wp
from warp._src import context

from binned_apply_warp import BinnedApplyStage, kernel_nodes
from cuda_replay import check_cuda
from reference import check_gpu_versions


def inputs(components, scenario):
    random = np.random.default_rng(734)
    records = 8192
    keys = (random.integers(-2, 512, records, dtype=np.int64) << 32) | np.arange(records, dtype=np.int64)
    values = random.normal(size=(records, components)).astype(np.float32)
    initial = random.normal(size=(500, components)).astype(np.float32)
    if scenario == "exponent bins":
        # Keep a destination's values on the same scale so the small bins
        # survive reduction with the large bins present in the same launch.
        exponents = ((keys >> 32) % 277) - 149
        with np.errstate(over="ignore"):
            values = np.ldexp(values, exponents[:, None]).astype(np.float32)
    elif scenario == "nonfinite and mixed magnitudes":
        with np.errstate(over="ignore"):
            values = np.ldexp(values, random.integers(-147, 128, values.shape)).astype(np.float32)
        values[0::77] = np.nan
        values[17::223] = np.inf
        values[25::197] = -np.inf
        values[1::59] = -0.0
        values[2::59] = 0.0
    return keys, values, initial


def capture_reduction(keys, values, initial):
    core = context.runtime.core
    gpu_keys = wp.array(keys, dtype=wp.int64)
    gpu_values = wp.array(values, dtype=wp.float32)
    destination = wp.array(initial, dtype=wp.float32)
    records, components = values.shape
    # ADD, Float32, and run-to-run deterministic reduction in the pinned Warp ABI.
    add, float32, run_to_run = 0, 1, 1
    workspace_size = core.wp_deterministic_sort_reduce_workspace_size(records, add, float32, components, run_to_run)
    workspace = wp.empty(workspace_size, dtype=wp.uint8)
    with wp.ScopedCapture() as capture:
        core.wp_deterministic_sort_reduce_device(
            gpu_keys.ptr, gpu_values.ptr, records, destination.ptr, initial.shape[0],
            add, float32, components, run_to_run, workspace.ptr, workspace_size,
        )
    # The graph refers to these allocations by address.
    return capture.graph, destination, (gpu_keys, gpu_values, workspace)


def reduce(keys, values, initial, stage=None, driver=None):
    graph, destination, _buffers = capture_reduction(keys, values, initial)
    components = values.shape[1]
    if stage is not None:
        stage.replace(graph)
        if stage.replacements != components:
            raise RuntimeError(f"Expected {components} binned publication kernels, got {stage.replacements}")
        if stage.reduction is not None and stage.reduction.record_index is not None:
            if stage.record_index_replacements != int(components > 1):
                raise RuntimeError(f"Unexpected record index launch count for {components} components")
    wp.capture_launch(graph)
    output = (destination.numpy().view(np.uint32),)
    if driver is None:
        return output
    params = publication_parameters(driver, graph, components)
    keys_address, values_address, count_address = (
        ct.cast(params.args[i], ct.POINTER(ct.c_void_p)).contents.value for i in range(3)
    )
    count = wp.array(ptr=count_address, shape=(1,), dtype=wp.int32).numpy().item()
    unique = wp.array(ptr=keys_address, shape=(count,), dtype=wp.int32).numpy()
    accumulators = wp.array(ptr=values_address, shape=(count, 6), dtype=wp.uint32).numpy()
    return output + (unique, accumulators)


def publication_parameters(driver, graph, components):
    shape = "scalar" if components == 1 else "component"
    matches = []
    for _, params, name in kernel_nodes(driver, graph.graph):
        if f"apply_binned_float_{shape}" not in name:
            continue
        if shape == "scalar" or ct.cast(params.args[6], ct.POINTER(ct.c_int)).contents.value == components - 1:
            matches.append(params)
    params, = matches
    return params


def time_publication(stage, components):
    rng = np.random.default_rng(99)
    records, rows = 128000, 21600
    keys = (rng.integers(0, rows, records, dtype=np.int64) << 32) | np.arange(records, dtype=np.int64)
    values = rng.normal(size=(records, components)).astype(np.float32)
    source, destination, _buffers = capture_reduction(keys, values, np.zeros((rows, components), dtype=np.float32))
    wp.capture_launch(source)
    wp.synchronize()

    shape = "scalar" if components == 1 else "component"
    symbol = f"apply_binned_float_{shape}_kernel"
    params = publication_parameters(stage.driver, source, components)
    if not params.func or not params.args:
        raise RuntimeError("Expected a native binned publication with captured arguments")
    variants = []
    for function in (ct.c_void_p(params.func), stage.functions[symbol]):
        with wp.ScopedCapture() as capture:
            check_cuda(stage.driver.cuLaunchKernel(
                function, params.grid_x, params.grid_y, params.grid_z,
                params.block_x, params.block_y, params.block_z, params.shared,
                ct.c_void_p(wp.get_stream().cuda_stream), params.args, None,
            ), "launch frozen binned publication")
        variants.append(capture.graph)

    seed = wp.clone(destination)
    outputs = []
    for variant in variants:
        wp.copy(destination, seed)
        wp.capture_launch(variant)
        outputs.append(destination.numpy().view(np.uint32))
    np.testing.assert_array_equal(*outputs)

    before, after = wp.Event(enable_timing=True), wp.Event(enable_timing=True)
    times = [[], []]
    for trial in range(72):
        for index in (trial % 2, 1 - trial % 2):
            wp.copy(destination, seed)
            wp.record_event(before)
            wp.capture_launch(variants[index])
            wp.record_event(after)
            wp.synchronize_event(after)
            if trial >= 12:
                times[index].append(wp.get_event_elapsed_time(before, after)*1000)
    print(f"{components} component(s), {params.grid_x} blocks × {params.block_x} threads, "
          f"median Warp {median(times[0]):.3f} µs, Rumoca {median(times[1]):.3f} µs")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("cubin", type=Path)
    parser.add_argument("--reduce-cubin", type=Path, help="Also compare generated reduce-by-key outputs")
    parser.add_argument("--readelf", default="readelf", help="Read entry symbols from the binned reduction cubin")
    parser.add_argument("--time-publication", action="store_true", help="Time isolated launches on frozen buffers")
    args = parser.parse_args()
    check_gpu_versions()
    with wp.ScopedDevice("cuda:0"):
        stage = BinnedApplyStage(args.cubin, args.reduce_cubin, args.readelf)
        try:
            checked = 0
            driver = stage.driver if args.reduce_cubin is not None else None
            for scenario in ("ordinary", "exponent bins", "nonfinite and mixed magnitudes"):
                for components in (1, 3, 6):
                    arrays = inputs(components, scenario)
                    reference = reduce(*arrays, driver=driver)
                    candidate = reduce(*arrays, stage=stage, driver=driver)
                    for field, expected, actual in zip(("destination", "keys", "accumulator"), reference, candidate):
                        np.testing.assert_array_equal(
                            expected, actual, err_msg=f"{field} with {components} components, {scenario}",
                        )
                        checked += actual.size
            print(f"Matched {checked} {'output fields' if driver else 'Binary32 outputs'} bitwise")
            if args.time_publication:
                for components in (1, 3, 6):
                    time_publication(stage, components)
        finally:
            stage.close()


if __name__ == "__main__":
    main()
