"""Rest-pose inertia for the pinned 14-motor Velocity2 environment.

The host sequence follows set_const / set_const_0 in MuJoCo Warp 3.8.1
_src/io.py. Keep the same render fields and solver scaling, and replace
the serial solves with the generated rest-pose graph.
"""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2025 The Newton Developers.
# Copyright 2026 CogniPilot Foundation.

import torch
import warp as wp
from mujoco_warp._src import io, smooth

from backlash_weights import OUTPUTS, allocate


def refresh_references(m, d):
    smooth.camlight(m, d)
    smooth.transmission(m, d)
    wp.launch(io._compute_meaninertia, dim=d.nworld,
              inputs=[m.nv, m.is_sparse, m.dof_Madr, d.qM], outputs=[m.stat.meaninertia])
    wp.launch(io._compute_cam_pos0, dim=(d.nworld, m.ncam),
              inputs=[m.cam_bodyid, m.cam_targetbodyid, d.cam_xpos, d.cam_xmat,
                      d.xpos, d.subtree_com], outputs=[m.cam_pos0, m.cam_poscom0, m.cam_mat0])
    wp.launch(io._compute_light_pos0, dim=(d.nworld, m.nlight),
              inputs=[m.light_bodyid, m.light_targetbodyid, d.light_xpos, d.light_xdir,
                      d.xpos, d.subtree_com], outputs=[m.light_pos0, m.light_poscom0, m.light_dir0])


class ResetWeights:
    """Only active between the last integration tick and the forward refresh."""

    def __init__(self, sim, plant):
        self.sim, self.plant = sim, plant
        self.calls = 0
        m = sim.wp_model
        if (m.ntendon or m.nflex or m.ncam != 1 or m.nlight != 1
                or (m.actuator_biasprm.numpy()[:, :, 2] > 0).any()):
            raise ValueError("Expected the Velocity2 rest graph without tendon, flex or dampratio")
        b = plant.bindings
        b.model["actuator_acc0"] = wp.to_torch(m.actuator_acc0)
        allocate(b)
        self.saved = torch.empty_like(b.data["qpos"])
        self.copies = [(b.model[key], b.data[field]) for field, key in OUTPUTS.items()]

    def __call__(self, level):
        plant = self.plant
        if not plant.handle or torch.cuda.current_stream().cuda_stream != 0:
            raise RuntimeError("Rest-pose graph invoked outside the learner callback")
        if level.name not in ("set_const", "set_const_0", "set_const_fixed"):
            raise ValueError(f"Unexpected recomputation level {level}")
        m, d = self.sim.wp_model, self.sim.wp_data
        with wp.ScopedDevice(self.sim.wp_device):
            if level.name != "set_const_0":
                io.set_const_fixed(m, d)
            if level.name == "set_const_fixed":
                return
            b = plant.bindings
            self.saved.copy_(b.data["qpos"])
            try:
                b.data["qpos"].copy_(b.model["qpos0"])
                if plant.tick(plant.handle, 2):
                    raise RuntimeError("Rest-pose graph submission failed")
                for target, source in self.copies:
                    target.copy_(source)
                refresh_references(m, d)
                self.calls += 1
            finally:
                b.data["qpos"].copy_(self.saved)
