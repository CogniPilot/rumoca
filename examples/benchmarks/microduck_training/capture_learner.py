# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Record a real, untimed Pollen PPO update for learner parity checks."""

from contextlib import contextmanager
from importlib.metadata import version
from pathlib import Path
from unittest.mock import patch
import sys


@contextmanager
def capture_update(learner, worlds, output, layout=(65, 80, 15)):
    if version("rsl-rl-lib") != "5.0.1":
        raise RuntimeError("The capture requires the pinned rsl-rl-lib 5.0.1")
    sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "agibot_speed"))
    try:
        from policy_capture import PolicyCapture, save_floats, snapshot
    finally:
        sys.path.pop(0)
    actor, critic, actions = layout
    final = {}
    returns = learner.compute_returns
    update = learner.update

    def bootstrap(observations):
        final["actor_final"] = snapshot(observations["actor"], (worlds, actor))
        return returns(observations)

    output.mkdir(parents=True)
    with PolicyCapture(worlds, (("actor", actor), ("critic", critic)), actions=actions) as capture:
        capture.attach(learner)
        def recorded_update(*args, **kwargs):
            losses = update(*args, **kwargs)
            # The logger exports the policy after updating. Those extra forward
            # calls are outside the capture and can trace through Python hooks.
            capture.close()
            return losses

        with patch.object(learner, "compute_returns", bootstrap), patch.object(
            learner, "update", recorded_update
        ):
            yield
    capture.write(output)
    save_floats(output / "rollout", final)
    (output / "rsl_5_0_1.txt").write_text(f"{actor} {critic} {actions}\n")
