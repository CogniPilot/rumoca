# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Observe startup in the pinned Pollen comparison before the timed learner."""

from contextlib import ExitStack
from functools import wraps
from time import perf_counter, process_time
from unittest.mock import patch


class Startup(ExitStack):
    """Record nonoverlapping intervals at entry to each initialization stage."""

    def __init__(self):
        super().__init__()
        self.stages = []
        self.last = None
        self.finished = False

    def mark(self, label):
        if self.finished:
            return
        wall, cpu = perf_counter(), process_time()
        if self.last is not None:
            name, first, used = self.last
            self.stages.append({"stage": name, "seconds": wall - first, "cpu_seconds": cpu - used})
        self.last = label, wall, cpu
        print(f"[Lab setup {len(self.stages) + 1}] {label}", flush=True)

    def watch(self, owner, attribute, label):
        original = getattr(owner, attribute)

        @wraps(original)
        def observed(*args, **kwargs):
            self.mark(label)
            return original(*args, **kwargs)

        self.enter_context(patch.object(owner, attribute, observed))

    def observe_environment(self):
        from mjlab.envs.manager_based_rl_env import ManagerBasedRlEnv, Scene, Simulation
        from mjlab.sim.sim import mjwarp

        self.watch(Scene, "__init__", "Building Pollen scene and actuators")
        self.watch(Scene, "compile", "Compiling the MuJoCo scene")
        self.watch(Simulation, "__init__", "Initializing MuJoCo state")
        self.watch(mjwarp, "put_model", "Deploying the model to Warp")
        self.watch(mjwarp, "put_data", "Allocating Warp worlds")
        self.watch(Simulation, "create_graph", "Capturing physics graphs")
        self.watch(Scene, "initialize", "Binding scene components")
        self.watch(ManagerBasedRlEnv, "load_managers", "Preparing observations and rewards")

    def finish(self, result):
        self.close()
        self.mark("Collecting the first rollout")
        self.finished = True
        result["startup_stages"] = self.stages
        result["startup_seconds"] = sum(entry["seconds"] for entry in self.stages)
