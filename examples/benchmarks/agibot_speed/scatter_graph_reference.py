# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Pass graphs from the pinned robot reference harness to Rumoca's Rust binder."""

import ctypes as ct
import os
from pathlib import Path

from binned_apply_warp import BinnedApplyStage


class ScatterCounts(ct.Structure):
    _fields_ = [
        (name, ct.c_size_t)
        for name in (
            "radix", "reduce_init", "reduction", "publication", "record_index",
            "counter_scan_init", "counter_scan", "counter_prepare", "counter_publish",
            "counter_writeback", "counter_validate",
            "buffer_fill", "strided_scan_init", "strided_scan",
        )
    ]


class NativeScatterStage:
    capture_branches = BinnedApplyStage.capture_branches

    def __init__(self, args):
        self.library = ct.CDLL(args.native_scatter)
        self.library.rumoca_scatter_open.argtypes = [ct.c_char_p] * 5
        self.library.rumoca_scatter_open.restype = ct.c_void_p
        self.library.rumoca_scatter_replace.argtypes = [
            ct.c_void_p, ct.POINTER(ct.c_void_p), ct.c_size_t, ct.POINTER(ScatterCounts),
        ]
        self.library.rumoca_scatter_replace.restype = ct.c_int
        self.library.rumoca_scatter_close.argtypes = [ct.c_void_p]
        self.library.rumoca_scatter_close.restype = None
        self.library.rumoca_scatter_last_error.restype = ct.c_char_p
        self.handle = self.library.rumoca_scatter_open(*map(os.fsencode, (
            args.scatter_radix_cubin, args.scatter_counter_cubin,
            args.binned_reduce_cubin, args.binned_apply_cubin, args.readelf,
        )))
        if not self.handle:
            raise RuntimeError(self.library.rumoca_scatter_last_error().decode())
        self.counts = ScatterCounts()

    def replace(self, graph, branches=()):
        if graph.graph_exec is not None:
            raise RuntimeError("Scatter kernels must be bound before graph instantiation")
        handles = (graph.graph.value, *branches)
        raw = (ct.c_void_p * len(handles))(*handles)
        if self.library.rumoca_scatter_replace(self.handle, raw, len(handles), ct.byref(self.counts)):
            raise RuntimeError(self.library.rumoca_scatter_last_error().decode())

    @property
    def replacements(self):
        return self.counts.publication

    @property
    def reduction_replacements(self):
        return self.counts.reduction

    @property
    def record_index_replacements(self):
        return self.counts.record_index

    @property
    def counter_prefix_replacements(self):
        return self.counts.counter_scan

    @property
    def counter_replacements(self):
        return {
            "make_counter_prefix_states_kernel": self.counts.counter_prepare,
            "scatter_counter_prefixes_kernel": self.counts.counter_publish,
            "writeback_counter_totals_kernel": self.counts.counter_writeback,
            "validate_counter_replay_kernel": self.counts.counter_validate,
        }

    def graph_counts(self):
        return {
            "scatter_radix_nodes_replaced": self.counts.radix,
            "binned_reduce_init_nodes_replaced": self.counts.reduce_init,
            "binned_counter_scan_init_nodes_replaced": self.counts.counter_scan_init,
            "buffer_fill_nodes_replaced": self.counts.buffer_fill,
            "strided_scan_init_nodes_replaced": self.counts.strided_scan_init,
            "strided_scan_nodes_replaced": self.counts.strided_scan,
        }

    def close(self):
        if self.handle:
            self.library.rumoca_scatter_close(self.handle)
            self.handle = None


def add_scatter_arguments(parser):
    parser.add_argument("--binned-apply-cubin", type=Path, help="Use generated binned publication launches")
    parser.add_argument("--binned-reduce-cubin", type=Path, help="Use generated binned deposit and merge")
    parser.add_argument("--native-scatter", type=Path, help="Bind reference graph nodes using the Rust scatter library")
    parser.add_argument("--scatter-radix-cubin", type=Path, help="Standalone generated radix sort module")
    parser.add_argument("--scatter-counter-cubin", type=Path, help="Standalone generated counter module")
    parser.add_argument("--readelf", default="readelf", help="Read symbols from the candidate CUDA modules")


def validate_scatter_arguments(parser, args):
    if args.binned_reduce_cubin and not args.binned_apply_cubin:
        parser.error("--binned-reduce-cubin requires --binned-apply-cubin")
    if args.native_scatter and not all((
        args.binned_apply_cubin, args.binned_reduce_cubin,
        args.scatter_radix_cubin, args.scatter_counter_cubin,
    )):
        parser.error("--native-scatter requires all four scatter cubins")
    if not args.native_scatter and (args.scatter_radix_cubin or args.scatter_counter_cubin):
        parser.error("Standalone radix and counter cubins require --native-scatter")


def open_scatter_stage(args):
    if args.native_scatter:
        return NativeScatterStage(args)
    return BinnedApplyStage(args.binned_apply_cubin, args.binned_reduce_cubin, args.readelf)
