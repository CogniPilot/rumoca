"""CPU controls for the common evaluator in Pollen's pinned Python environment."""

import os
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import evaluate


class WalkingTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.enterClassContext(patch.dict(os.environ, MUJOCO_GL="disable", CUDA_VISIBLE_DEVICES=""))
        import torch
        from mjlab.scripts import train

        cls.torch = torch
        cls.train = train

    def test_fixed_commands_preserve_unrelated_curricula(self):
        config = self.train.TrainConfig.from_task(evaluate.FLAT_WALKING).env
        before = set(config.curriculum)
        self.assertNotIn("command_vel", before)
        limits = [0.25, 0.25, 0.35, 0.15]
        evaluate.set_walking_command(config, 0.25)
        evaluate.set_head_pose_ranges(config, limits)
        self.assertEqual(set(config.curriculum), before - {"standing_envs", "head_pose_range"})
        twist = config.commands["twist"]
        self.assertEqual(twist.ranges.lin_vel_x, (0.25, 0.25))
        self.assertEqual(twist.ranges.lin_vel_y, (0.0, 0.0))
        self.assertEqual(twist.ranges.ang_vel_z, (0.0, 0.0))
        self.assertEqual(twist.rel_forward_envs, 0.0)
        self.assertEqual(twist.rel_turn_in_place_envs, 0.0)
        self.assertEqual(config.commands["head_pose"].ranges, tuple((-x, x) for x in limits))

    def recorder(self):
        from mjlab.managers.recorder_manager import RecorderManager

        torch = self.torch
        config = SimpleNamespace(recorders={}, commands={"twist": SimpleNamespace(entity_name="robot")})
        trace = evaluate.WalkingDiagnostics(config, steps=5)
        indexing = SimpleNamespace(free_joint_q_adr=torch.arange(2, 9))
        qpos = torch.zeros(4, 9)
        qpos[:, 2] = torch.arange(4) * 12
        twist = torch.tensor([[0.25, 0.0, 0.0]] * 4)
        terms = {
            "time_out": torch.tensor([False, True, True, False]),
            "fell_over": torch.tensor([True, False, True, False]),
        }
        env = SimpleNamespace(
            num_envs=4, device="cpu", sim=SimpleNamespace(data=SimpleNamespace(qpos=qpos)),
            scene={"robot": SimpleNamespace(data=SimpleNamespace(indexing=indexing))},
            episode_length_buf=torch.tensor([2, 5, 5, 5]),
            termination_manager=SimpleNamespace(active_terms=list(terms), get_term=terms.__getitem__),
            command_manager=SimpleNamespace(get_command=lambda name: twist),
        )
        env.recorder_manager = RecorderManager(config.recorders, env)
        trace.begin(env)
        trace.observe_command(env)
        return trace, env

    def test_first_terminal_position_and_timeout_only(self):
        trace, env = self.recorder()
        torch = self.torch
        xy = env.sim.data.qpos[:, 2:4]
        xy[0] += torch.tensor([3.0, 4.0])
        env.recorder_manager.record_pre_reset(torch.tensor([0]))
        xy[0] = 999.0  # This world ends again before its peers.
        xy[1:, 1] += torch.tensor([1.0, 2.0, -4.0])
        env.recorder_manager.record_pre_reset(torch.tensor([0, 1, 2]))
        xy[:3] = -200.0
        alive = torch.tensor([False, False, False, True])
        result = trace.report(env, alive, 0.25)
        self.assertEqual(result["mean_horizontal_displacement_m"], (5 + 1 + 2 + 4) / 4)
        # One pure timeout and one uninterrupted world. Falling on the final frame fails.
        self.assertEqual(result["survived_to_horizon_fraction"], 0.5)
        self.assertEqual(result["forward_command_min_mps"], 0.25)
        self.assertEqual(result["forward_command_max_mps"], 0.25)

    def test_command_drift_and_missing_terminal_capture_are_rejected(self):
        trace, env = self.recorder()
        alive = self.torch.tensor([False, True, True, True])
        with self.assertRaisesRegex(RuntimeError, "Terminal positions"):
            trace.report(env, alive, 0.25)
        twist = env.command_manager.get_command("twist")
        twist[1, 0] = 0.3
        trace.observe_command(env)
        twist[1, 0] = 0.25
        trace.observe_command(env)
        with self.assertRaisesRegex(RuntimeError, "Walking command drifted"):
            trace.report(env, alive, 0.25)


if __name__ == "__main__":
    unittest.main()
