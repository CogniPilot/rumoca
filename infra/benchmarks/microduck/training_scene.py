# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Initialize the upstream flat task and validate the compiled learner contract."""

import numpy as np

from initial_worlds import batched_put_data
from pollen_scene import Snapshot, initial, initialize


def check_recipe(config):
    """Reject task changes that would make the compiled PPO update a different experiment."""
    agent = config.agent
    if (config.env.decimation != 4 or config.env.sim.mujoco.timestep != 0.005
            or agent.num_steps_per_env != 24 or agent.clip_actions is not None):
        raise ValueError("Expected 24 unclipped actions per world with four 5 ms ticks each")
    for network in (agent.actor, agent.critic):
        if (network.class_name != "MLPModel" or network.hidden_dims != (512, 256, 128)
                or network.activation != "elu" or not network.obs_normalization
                or network.cnn_cfg is not None or network.rnn_type is not None):
            raise ValueError("Pollen network changed since the CUDA learner was compiled")
    if agent.actor.distribution_cfg != dict(class_name="GaussianDistribution", init_std=1.0,
                                           std_type="scalar") or agent.critic.distribution_cfg:
        raise ValueError("Expected a learned Gaussian actor and a scalar value critic")
    recipe = dict(class_name="PPO", optimizer="adam", gamma=0.99, lam=0.95, clip_param=0.2,
                  num_learning_epochs=5, num_mini_batches=4, learning_rate=0.001,
                  schedule="adaptive", desired_kl=0.01, max_grad_norm=1.0, entropy_coef=0.01,
                  value_loss_coef=1.0, use_clipped_value_loss=True, symmetry_cfg=None,
                  normalize_advantage_per_mini_batch=False)
    for key, value in recipe.items():
        if getattr(agent.algorithm, key) != value:
            raise ValueError(f"Unsupported Pollen PPO setting for {key}")


def capture_start(path, vec, learner, obs, seed):
    save = Snapshot(path)
    env = vec.unwrapped
    initial(save, env, learner, obs)
    model = env.sim.mj_model
    for name in ("site_bodyid", "sensor_type", "sensor_adr", "sensor_dim", "sensor_objid",
                 "sensor_refid"):
        save(name, np.asarray(getattr(model, name), dtype="<i4"))
    for name in ("site_pos", "site_quat"):
        save(name, np.asarray(getattr(model, name), dtype="<f4"))
    save.finish(seed=seed, worlds=env.num_envs)


def start(path, worlds, seed):
    with batched_put_data():
        vec, learner, obs = initialize(worlds, seed, verify=check_recipe)
    try:
        capture_start(path, vec, learner, obs, seed)
        return vec, obs
    except BaseException:
        vec.close()
        raise
