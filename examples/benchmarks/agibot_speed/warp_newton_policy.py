"""Comparison only. Attach the generated Rumoca policy to a stock MuJoCo Warp graph."""

import ctypes as ct
from math import ceil
import tomllib

import numpy as np
import warp as wp

from cuda_replay import Kernel, check_cuda, dimensions
from reference import STEPS


def pointer(array, offset=0):
    return ct.c_uint64(array.ptr + offset * 8)


def update_kernel(build, decisions):
    """Check the generated horizon before the first PPO launch or graph capture."""
    directory = {6: "update", 24: "update24"}[decisions]
    path = build / directory / "policy_update.cubin"
    kernel = Kernel(path, "hosted_policy_predict_worlds")
    try:
        address, size = ct.c_uint64(), ct.c_size_t()
        status = kernel.driver.cuModuleGetGlobal_v2(
            ct.byref(address), ct.byref(size), kernel.module, b"HostedPolicyDecisionsV1")
        if status == 500:  # CUDA_ERROR_NOT_FOUND on legacy six-decision builds.
            compiled = 6
        else:
            check_cuda(status, "read PPO decision count symbol")
            marker = ct.c_uint32()
            if size.value != ct.sizeof(marker):
                raise ValueError(f"Invalid PPO decision count symbol in {path}")
            check_cuda(kernel.driver.cuMemcpyDtoH_v2(ct.byref(marker), address, size),
                       "read PPO decision count")
            compiled = marker.value
        if compiled != decisions:
            raise ValueError(f"{path} supports {compiled} decisions, expected {decisions}")
        return kernel
    except Exception:
        kernel.close()
        raise


class WarpPolicy:
    """Use the same Modelica actor and actuator cubins as the standalone Rust deployment."""

    def __init__(self, build, fixture, model, data, *, decisions=STEPS // 4):
        self.data = data
        self.fixture = fixture
        self.worlds = worlds = data.nworld
        self.weights = np.fromfile(fixture / "policy_weights.bin", "<f8").reshape(29, 32)
        self.noise = np.fromfile(fixture / "policy_noise.bin", "<f8").reshape(decisions, worlds, 29)
        if not np.isfinite(self.weights).all() or not np.isfinite(self.noise).all():
            raise ValueError("Invalid initial policy weights or noise")
        self.w, self.eps = wp.array(np.pad(self.weights, ((0, 1), (0, 0)))), wp.array(self.noise)
        signals = build / "signals"
        self.layout = layout = tomllib.loads((signals / "generated/policy_signals_layout.toml").read_text())
        self.actor = Kernel(build / "policy_actor.cubin", "hosted_policy_actor")
        self.model = Kernel(signals / "policy_signals.cubin", "Agibot089PolicySignals_refresh_batch")
        self.bridge = Kernel(signals / "policy_signals_bridge.cubin", "sonic_policy_gather_state")
        self.scatter = self.bridge.entry("sonic_policy_scatter_motor")
        self.by_world = dimensions(ceil(worlds / 128), 128)
        self.by_motor = dimensions(ceil(worlds * 29 / 128), 128)
        self.y = wp.empty((worlds, layout["y_stride"]), dtype=wp.float64)
        self.p = wp.empty((worlds, layout["p_stride"]), dtype=wp.float64)
        self.workspace = wp.empty(worlds * max(1, layout["workspace"]), dtype=wp.uint8)
        self.status = wp.empty(worlds, dtype=wp.int32)
        self.lanes = tuple(map(ct.c_uint32, (layout["y_stride"], layout["p_stride"], worlds)))
        self.model.launch(dimensions(1, 1), (pointer(self.workspace),),
                          self.model.entry("Agibot089PolicySignals_typed_workspace_attach"))
        self.model.launch(self.by_world, (pointer(self.y), pointer(self.p), *self.lanes),
                          self.model.entry("Agibot089PolicySignals_load_starts_batch"))
        motors = np.r_[12:29, 0:12]
        joints = model.actuator_trnid[motors, 0]
        self.q, self.v, self.ctrl = (wp.array(ids.astype("<i4")) for ids in (
            model.jnt_qposadr[joints], model.jnt_dofadr[joints], model.actuator_ctrladr[motors]))
        params = self.p.numpy()
        params[:, layout["standingPosition"]:][:, :29] = data.qpos.numpy()[:, model.jnt_qposadr[joints]]
        params[:, layout["command"]:][:, :3] = [0.25, 0, 0]
        self.p.assign(params)
        data.ctrl.zero_()

    def refresh(self):
        self.model.launch(self.by_world, (ct.c_double(0), pointer(self.y), pointer(self.p),
                                          pointer(self.status), *self.lanes))

    def gather(self):
        d = self.data
        self.bridge.launch(self.by_world, (pointer(self.p), pointer(d.qpos), pointer(d.qvel), pointer(d.time),
                                           pointer(self.q), pointer(self.v), ct.c_uint32(self.worlds),
                                           ct.c_uint32(68), ct.c_uint32(61)))
        self.refresh()

    def drive(self, step):
        self.gather()
        if step % 4 == 0:
            self.actor.launch(self.by_motor, (
                pointer(self.w), pointer(self.y, self.layout["observation"]),
                pointer(self.eps, step // 4 * self.worlds * 29), pointer(self.p, self.layout["action"]),
                ct.c_uint32(self.worlds), ct.c_uint32(29), ct.c_uint32(1), *self.lanes[:2]))
            self.refresh()
        self.bridge.launch(self.by_motor, (pointer(self.y), pointer(self.data.ctrl), pointer(self.ctrl),
                                           ct.c_uint32(self.worlds), ct.c_uint32(31)), self.scatter)

    def read(self, output, step):
        if self.status.numpy().any():
            raise RuntimeError("Policy model failed on the Warp reference")
        if step % 4 == 0:
            for name, source, width in (("observation", self.y, 32), ("action", self.p, 29)):
                offset = self.layout[name]
                output["policy_" + name].append(source.numpy()[:, offset:offset + width].copy())
        if step % 4 == 3:
            self.gather()
            values = self.y.numpy()
            output["policy_reward"].append(values[:, self.layout["trainingReward"]])
            output["policy_terminal"].append(values[:, self.layout["terminal"]])

    def close(self):
        for kernel in (self.actor, self.model, self.bridge):
            kernel.close()


class WarpUpdate:
    """Bind stock Warp's collected transitions to the same compiled Modelica update."""

    def __init__(self, policy, build, epochs, gradient_threads=128):
        self.policy, self.epochs = policy, epochs
        self.decisions, self.worlds = policy.noise.shape[:2]
        if self.worlds < 1 or policy.noise.shape != (self.decisions, self.worlds, 29):
            raise ValueError("Expected one 29-action draw per decision and world")
        self.kernel = update_kernel(build, self.decisions)
        n = self.worlds * self.decisions
        self.old = wp.clone(policy.w)
        self.first, self.second = wp.empty_like(self.old), wp.empty_like(self.old)
        self.noise = wp.array(policy.noise / 0.05)
        shapes = (n*32, n*29, n, n, n*31, n*2, n*30, 960, 1)
        (self.obs, self.act, self.reward, self.done, self.pred, self.adv,
         self.slopes, self.grad, self.divisor) = (wp.empty(size, dtype=wp.float64) for size in shapes)
        self.restore = []
        self.gradient_threads = None
        self.select_gradient_width(gradient_threads)

    def select_gradient_width(self, threads):
        """Mirror the shared learner's independent coefficients on the comparison arm."""
        if threads == self.gradient_threads:
            return
        if not 32 <= threads <= 1024 or threads % 32:
            raise ValueError("Expected a whole-warp PPO gradient width")
        self.gradient_threads = threads
        self.graph = self.capture_update(0, self.noise)

    def capture_update(self, update, normalized_noise):
        # Adam's bias correction uses the cumulative epoch, passed by value.
        policy, n = self.policy, self.worlds * self.decisions
        with wp.ScopedCapture() as capture:
            if update:
                wp.copy(self.old, policy.w)
            for i in range(1, self.epochs + 1):
                self.launch("predict_worlds", n*30, policy.w, self.old, self.obs, self.pred)
                self.launch("advantage", self.worlds, self.pred, self.reward, self.adv)
                self.launch("slopes", n, self.pred, self.adv, normalized_noise, self.slopes)
                self.launch("gradient", 960, self.slopes, self.obs, self.grad)
                self.launch("divisor", 1, self.grad, self.divisor)
                self.launch("adam", 960, policy.w, self.first, self.second, self.grad, self.divisor,
                            step=update * self.epochs + i)
        return capture.graph

    def episodes(self, reset, updates):
        """Capture each episode boundary and keep all graph inputs resident."""
        graphs = [(None, self.graph)]
        if updates == 1:
            return graphs
        policy = self.policy
        self.restore = [(dst, wp.clone(dst)) for dst in (self.old, policy.eps)]
        self.draws = []
        for update in range(1, updates):
            path = policy.fixture / f"update_{update}" / "policy_noise.bin"
            raw = np.fromfile(path, "<f8").reshape(policy.noise.shape)
            if not np.isfinite(raw).all():
                raise ValueError(f"Invalid policy noise in {path}")
            eps, normalized = wp.array(raw), wp.array(raw / 0.05)
            self.draws.append((eps, normalized))
            with wp.ScopedCapture() as boundary:
                for dst, src in reset:
                    wp.copy(dst, src)
                wp.copy(policy.eps, eps)
            graphs.append((boundary.graph, self.capture_update(update, normalized)))
        return graphs

    def launch(self, name, count, *arrays, step=None):
        args = [pointer(array) for array in arrays]
        args.append(ct.c_uint32(self.worlds if step is None else step))
        threads = self.gradient_threads if name == "gradient" else (1 if count == 1 else 128)
        self.kernel.launch(dimensions(ceil(count / threads), threads),
                           args, self.kernel.entry("hosted_policy_" + name))

    def reset(self):
        for dst, src in self.restore:
            wp.copy(dst, src)
        wp.copy(self.policy.w, self.old)
        self.first.zero_()
        self.second.zero_()

    def collect(self, decision, after):
        p = self.policy
        ports = (("trainingReward", p.y, self.reward, 1), ("terminal", p.y, self.done, 1)) if after else (
            ("observation", p.y, self.obs, 32), ("action", p.p, self.act, 29))
        for name, src, dst, width in ports:
            for lane in range(self.worlds):
                wp.copy(dst, src.flatten(), dest_offset=(decision * self.worlds + lane) * width,
                        src_offset=lane * src.shape[1] + p.layout[name], count=width)

    def check(self, trace):
        for key, buf in (("ppo_weights", self.policy.w), ("ppo_first", self.first), ("ppo_second", self.second)):
            values = buf.numpy()
            if not np.isfinite(values).all():
                raise RuntimeError(f"Nonfinite {key} in the Warp comparison")
            if key in trace and not np.array_equal(values.view(np.uint64), trace[key].view(np.uint64)):
                raise RuntimeError(f"Stock Warp training replay differs in {key}")
            trace[key] = values.copy()
        trace["ppo_epochs"] = self.epochs

    def check_history(self, trace):
        """Read the actual device buffers used by the captured rollout and PPO update."""
        shape = (self.decisions, self.worlds)
        for name, source, tail in (
            ("noise", self.policy.eps, (29,)), ("observation", self.obs, (32,)),
            ("action", self.act, (29,)), ("reward", self.reward, ()), ("terminal", self.done, ()),
        ):
            key = f"policy_{name}"
            values = source.numpy().reshape(shape + tail)
            if not np.isfinite(values).all():
                raise RuntimeError(f"Nonfinite {key} in the Warp comparison")
            if key in trace and not np.array_equal(values.view(np.uint64), trace[key].view(np.uint64)):
                raise RuntimeError(f"Stock Warp rollout differs in {key}")
            trace[key] = values.copy()
