# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""External comparison only. Substitute Rumoca's minibatch graph for PPO.update.

RSL-RL owns the rollout, per-step normalizers, bootstrap, GAE and optimizer
checkpoint. All tensor transfers stay on the same CUDA device. See the Rust
mjlab_update example for the ordered ABI and graph lifetime.
"""

import ctypes as ct
from importlib.metadata import version
import os

import torch
from rsl_rl.algorithms import PPO
from rsl_rl.models import MLPModel
from rsl_rl.modules.distribution import GaussianDistribution


class _Region(ct.Structure):
    _fields_ = [("address", ct.c_uint64), ("words", ct.c_size_t)]


def _bind(path):
    lib = ct.CDLL(os.fspath(path))
    lib.rumoca_mjlab_open.argtypes = [
        ct.c_char_p, ct.c_char_p, ct.c_void_p, ct.POINTER(ct.c_uint32), ct.c_double,
    ]
    lib.rumoca_mjlab_open.restype = ct.c_void_p
    lib.rumoca_mjlab_step.argtypes = [
        ct.c_void_p, ct.POINTER(_Region), ct.c_size_t, ct.POINTER(ct.c_double),
    ]
    lib.rumoca_mjlab_step.restype = ct.c_int
    lib.rumoca_mjlab_close.argtypes = [ct.c_void_p]
    lib.rumoca_mjlab_close.restype = ct.c_int
    return lib


def _width(net, outputs):
    if type(net) is not MLPModel or not net.obs_normalization or net.obs_normalizer.eps != 0.01:
        raise ValueError("Expected normalized RSL-RL MLP with epsilon 0.01")
    if len(net.obs_groups) != 1 or len(net.mlp) != 7:
        raise ValueError("Expected a single flat observation group and four dense layers")
    widths = (net.obs_dim, 512, 256, 128, outputs)
    for i, layer in enumerate(net.mlp):
        if i % 2:
            if type(layer) is not torch.nn.ELU or layer.alpha != 1.0:
                raise ValueError("Expected ELU with alpha 1")
        elif (type(layer) is not torch.nn.Linear or layer.bias is None
              or (layer.in_features, layer.out_features) != widths[i // 2:i // 2 + 2]):
            raise ValueError("Unexpected layer shape")
    return net.obs_dim


def _check(alg):
    if version("rsl-rl-lib") != "5.0.1" or torch.__version__.split("+")[0] != "2.9.1":
        raise ValueError("This comparison requires RSL-RL 5.0.1 and PyTorch 2.9.1")
    if type(alg) is not PPO or alg.rnd or alg.symmetry or alg.is_multi_gpu:
        raise ValueError("Expected single-device PPO without auxiliary losses")
    if alg.storage.training_type != "rl" or alg.storage.num_transitions_per_env != 24:
        raise ValueError("Expected the 24-decision PPO rollout")
    expected = dict(
        num_learning_epochs=5, num_mini_batches=4, gamma=0.99, lam=0.95, clip_param=0.2,
        entropy_coef=0.01, value_loss_coef=1.0, max_grad_norm=1.0, desired_kl=0.01,
        schedule="adaptive", normalize_advantage_per_mini_batch=False, use_clipped_value_loss=True,
    )
    for name, value in expected.items():
        if getattr(alg, name) != value:
            raise ValueError(f"Unsupported PPO {name}={getattr(alg, name)}")
    dist = alg.actor.distribution
    if type(dist) is not GaussianDistribution or dist.std_type != "scalar" or alg.critic.distribution is not None:
        raise ValueError("Expected a learned state-independent Gaussian and scalar critic")
    actions = dist.output_dim
    return (alg.storage.num_envs, _width(alg.actor, actions), _width(alg.critic, 1), actions)


def _optimizer(alg):
    opt = alg.optimizer
    if type(opt) is not torch.optim.Adam or len(opt.param_groups) != 1:
        raise ValueError("One common Adam group is required")
    group = opt.param_groups[0]
    if (group["betas"] != (0.9, 0.999) or group["eps"] != 1e-8 or group["weight_decay"] != 0
            or any(group[k] for k in ("amsgrad", "maximize", "capturable", "differentiable", "fused"))
            or group["foreach"] is False):
        raise ValueError("Unsupported Adam settings")
    params = [*alg.actor.parameters(), *alg.critic.parameters()]
    if len(params) != 17 or not all(p is q and p.requires_grad for p, q in zip(
            params, group["params"], strict=True)):
        raise ValueError("Unexpected PPO parameter order")
    if opt.state:
        steps = {state["step"].item() for state in opt.state.values()}
        if len(opt.state) != len(params) or len(steps) != 1:
            raise ValueError("Incomplete optimizer checkpoint")
        step = steps.pop()
        if step != int(step) or not 0 <= step < 2**24:
            raise ValueError("Adam step is outside the exact float32 range")
        return int(step)
    if group["lr"] != alg.learning_rate or alg.learning_rate != 0.001:
        raise ValueError("Unexpected starting learning rate")
    return 0


def _params(alg):
    """Use optimizer-owned buffers. Keep the original parameter identities."""
    state = alg.optimizer.state
    for net in (alg.actor, alg.critic):
        yield net.obs_normalizer._mean
        yield net.obs_normalizer._std
        for param in net.parameters():
            slots = state[param]
            if not slots:
                slots.update(step=torch.zeros((), device="cpu"), exp_avg=torch.zeros_like(param),
                             exp_avg_sq=torch.zeros_like(param))
            if param.grad is None:
                param.grad = torch.empty_like(param)
            yield param
            yield slots["exp_avg"]
            yield slots["exp_avg_sq"]
            yield param.grad


def _regions(tensors, device):
    for i, tensor in enumerate(tensors):
        kind = torch.int32 if i == 0 else torch.float32
        if tensor.device != device or tensor.dtype != kind or not tensor.is_contiguous():
            raise ValueError(f"Invalid device, precision or stride in PPO region {i}")
    return (_Region * len(tensors))(*(_Region(t.data_ptr(), t.numel()) for t in tensors))


def _rollout(alg):
    st = alg.storage
    if st.step != st.num_transitions_per_env:
        raise ValueError("Incomplete rollout")
    count = st.num_envs * st.step
    indices = torch.randperm(count, requires_grad=False, device=st.device)
    # PPO calls actor(stochastic_output=True) on every minibatch, discarding
    # the draw. Consume the same contiguous Gaussian draws in the same order
    # to leave the generator at the exact next rollout state.
    draws = torch.empty((count // alg.num_mini_batches, st.actions.shape[-1]), device=st.device)
    for _ in range(alg.num_learning_epochs * alg.num_mini_batches):
        draws.normal_()
    mean, std = st.distribution_params
    return [
        indices.int(), st.observations[alg.actor.obs_groups[0]], st.actions, mean, std,
        st.actions_log_prob, st.values, st.advantages, st.returns,
        st.observations[alg.critic.obs_groups[0]],
    ]


class _Session:
    def __init__(self, alg, build, library, cublas_lt):
        dims = _check(alg)
        self.step = _optimizer(alg)
        self.device = alg.storage.actions.device
        if self.device.type != "cuda" or torch.backends.cuda.matmul.fp32_precision != "tf32":
            raise ValueError("Expected the CUDA TF32 comparison deployment")
        self.alg = alg
        self.original = alg.update
        self.lib = _bind(library)
        # The legacy null stream has no queryable owning context. In that
        # case borrow a PyTorch stream and explicitly order its input reads.
        current = torch.cuda.current_stream(self.device)
        self.stream = current if current.cuda_stream else torch.cuda.Stream(device=self.device)
        shape = (ct.c_uint32 * 5)(*dims, self.step)
        self.handle = self.lib.rumoca_mjlab_open(
            os.fsencode(build), os.fsencode(cublas_lt), self.stream.cuda_stream, shape,
            alg.learning_rate,
        )
        if not self.handle:
            raise RuntimeError("Could not initialize generated PPO update")

    @torch.no_grad()
    def update(self):
        if not self.handle or self.step + 20 > 2**24:
            raise RuntimeError("Closed PPO session or exhausted exact optimizer step range")
        alg = self.alg
        last_mean = torch.empty(
            (alg.storage.step * alg.storage.num_envs // 4, alg.actor.distribution.output_dim),
            device=self.device,
        )
        tensors = [*_rollout(alg), *_params(alg), last_mean]
        result = (ct.c_double * 4)()
        self.stream.wait_stream(torch.cuda.current_stream(self.device))
        status = self.lib.rumoca_mjlab_step(self.handle, _regions(tensors, self.device), len(tensors), result)
        if status:
            raise RuntimeError("Generated PPO update failed")
        # Submission returns only after all writes, including clipped .grad
        # and Adam slots, are visible to the caller on the original device.
        self.step += 20
        for param, slots in alg.optimizer.state.items():
            torch.autograd.graph.increment_version([param, param.grad, slots["exp_avg"], slots["exp_avg_sq"]])
            slots["step"].fill_(self.step)
        alg.actor.distribution.update(last_mean)
        alg.learning_rate = alg.optimizer.param_groups[0]["lr"] = result[0]
        alg.storage.clear()
        return dict(zip(("value", "surrogate", "entropy"), result[1:], strict=True))

    def close(self):
        if self.handle:
            handle, self.handle = self.handle, None
            self.alg.update = self.original
            if self.lib.rumoca_mjlab_close(handle):
                raise RuntimeError("Generated PPO worker failed")


def install(alg, build, library, cublas_lt):
    """Replace only PPO.update until the returned session is closed."""
    session = _Session(alg, build, library, cublas_lt)
    alg.update = session.update
    return session
