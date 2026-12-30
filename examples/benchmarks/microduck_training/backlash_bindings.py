"""Borrow the pinned 34-DOF scene on the caller's CUDA device.

Keep this object and its source simulation alive while a graph uses as_dict().
Only moving geometry and site outputs are tightly packed. The static prefixes
stay in their original initialized storage.
"""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

from dataclasses import dataclass

import torch


MODEL = """
body_parentid body_mocapid body_weldid body_rootid body_jntadr body_jntnum
body_dofadr body_dofnum body_branch_start body_branches jnt_bodyid jnt_type
jnt_qposadr jnt_dofadr jnt_pos jnt_axis body_pos body_quat qpos0 body_ipos
body_iquat body_inertia body_mass body_subtreemass dof_bodyid dof_parentid
dof_Madr dof_armature dof_damping dof_frictionloss dof_invweight0 dof_solref
dof_solimp body_invweight0 site_bodyid site_pos site_quat geom_bodyid geom_pos
geom_quat qM_fullm_i M_rownnz M_rowadr M_colind mapM2M actuator_ctrlrange actuator_forcerange
actuator_gainprm actuator_gear actuator_trnid dof_jntid
geom_size geom_dataid mesh_graphadr mesh_vertadr mesh_polyadr mesh_vert mesh_polynormal
mesh_graph mesh_polymap mesh_polymapadr mesh_polymapnum mesh_polyvert mesh_polyvertadr
mesh_polyvertnum
""".split()

# The force specialization has neither activation dynamics nor a bias term.
# Some dormant bias parameters are nonzero, so check the actual dispatch enums.
ZERO = """
actuator_biastype actuator_gaintype actuator_dyntype actuator_trntype
jnt_actfrclimited jnt_stiffness dof_dampingpoly geom_gap geom_margin
""".split()
ONE = ["actuator_ctrllimited", "actuator_forcelimited"]
MOVING = {"site_xpos": 7, "site_xmat": 7, "geom_xpos": 75, "geom_xmat": 75}
ADVANCED = ["qpos", "qvel", "qacc_warmstart", "time"]
TRAINING_STAGES = ("kinematics", "forces", "inertia", "broadphase", "box-mesh", "heightfield",
                   "constraint", "newton", "sensors", "integration")
IMPLICIT = ["implicit_mass", "implicit_lower", "implicit_inverse", "implicit_acceleration"]
OUTPUTS = {
    "kinematics": """
        xpos xquat xanchor xaxis xmat xipos ximat geom_xpos geom_xmat
        site_xpos site_xmat subtree_com cinert cdof cdof_dot cvel crb qM
    """.split(),
    "forces": """
        qfrc_spring qfrc_damper qfrc_passive qfrc_bias actuator_force
        qfrc_actuator qfrc_smooth
    """.split(),
    "inertia": ["qLD", "qLDiagInv", "qacc_smooth"],
    "integration": ADVANCED + IMPLICIT,
}
# cacc and cfrc_int become sensor workspaces after the forward dynamics pass.
# Only compare those arrays against a capture at the same intermediate boundary.
STATE = ["ctrl", "qacc", "Ma", "qfrc_applied", "xfrc_applied", "cacc", "cfrc_int"]
DATA = STATE + [field for group in OUTPUTS.values() for field in group if field not in IMPLICIT]


def _layout(tensor, device):
    if tensor.device != device or device.type != "cuda" or not tensor.is_contiguous():
        raise ValueError("expected contiguous CUDA storage on the simulation device")
    dtypes = {torch.float32: "f32", torch.int32: "i32"}
    if tensor.dtype not in dtypes:
        raise ValueError(f"unsupported CUDA array type {tensor.dtype}")
    return dict(addr=tensor.data_ptr(), shape=list(tensor.shape), dtype=dtypes[tensor.dtype])


def _check_model(model):
    from mujoco_warp._src.types import DisableBit, IntegratorType

    if model.opt.integrator != IntegratorType.IMPLICITFAST or model.ntendon or model.na:
        raise ValueError("expected implicitfast without tendons or actuator state")
    if model.has_fluid or model.opt.disableflags & (
        DisableBit.ACTUATION | DisableBit.DAMPER | DisableBit.GRAVITY | DisableBit.CLAMPCTRL
    ):
        raise ValueError("expected standard actuators, gravity and joint dampers without fluid")
    if (model.opt.ccd_iterations != 50 or model.npair != 0
            or model.opt.disableflags & DisableBit.MULTICCD
            or not (model.opt.ccd_tolerance.numpy() == 1.0e-6).all()):
        raise ValueError("expected the Velocity2 implicit pairs and 50-iteration multi-contact CCD")
    if not model.is_sparse or model.nM != 335 or model.nC != 335 or model.ngravcomp != 0:
        raise ValueError("expected sparse Velocity2 inertia without gravity compensation")
    for names, expected in ((ZERO, 0), (ONE, 1)):
        for name in names:
            values = getattr(model, name).numpy()
            if not values.size or not (values == expected).all():
                raise ValueError(f"unsupported Backlash setting {name}")


def _model(model):
    from backlash_heightfield import model_arrays
    import warp as wp

    _check_model(model)
    arrays = {name: wp.to_torch(getattr(model, name)) for name in MODEL}
    arrays["gravity"] = wp.to_torch(model.opt.gravity)
    arrays["timestep"] = wp.to_torch(model.opt.timestep)
    arrays["ccd_tolerance"] = wp.to_torch(model.opt.ccd_tolerance)
    arrays.update(model_arrays(model))
    # Static schedule only. Retain per-world randomized inputs as live views.
    levels = [wp.to_torch(level) for level in model.qLD_updates]
    offsets = [0]
    for level in levels:
        offsets.append(offsets[-1] + level.shape[0])
    arrays["qLD_all_updates"] = torch.cat(levels)
    arrays["qLD_level_offsets"] = torch.tensor(offsets, device=levels[0].device, dtype=torch.int32)
    return arrays


@dataclass
class Bindings:
    model: dict[str, torch.Tensor]
    data: dict[str, torch.Tensor]

    @classmethod
    def from_sim(cls, sim):
        """Alias live scalar state and allocate packed moving pose suffixes."""
        import warp as wp

        model = _model(sim.wp_model)
        data = {
            name: wp.to_torch(getattr(sim.wp_data, name)) for name in DATA if name != "Ma"
        }
        data["Ma"] = wp.to_torch(sim.wp_data.efc.Ma)
        for key, source in zip(IMPLICIT, ("qM", "qLD", "qLDiagInv", "qvel"), strict=True):
            data[key] = torch.empty_like(data[source])
        for key, count in MOVING.items():
            data[key] = data[key].new_empty((data[key].shape[0], count, *data[key].shape[2:]))
        data["status"] = data["qvel"].new_zeros((1,), dtype=torch.int32)
        return cls(model, data)

    def as_dict(self):
        device = self.data["qvel"].device
        return dict(
            worlds=self.data["qvel"].shape[0],
            model={key: _layout(value, device) for key, value in self.model.items()},
            data={key: _layout(value, device) for key, value in self.data.items()},
        )

    def request(self, build, stages=TRAINING_STAGES):
        """Resolve the same compiled modules for isolation tests and live training."""
        def binary(stage):
            return str((build / stage / f"{stage}.cubin").resolve(strict=True))

        request = {stage: binary(stage) for stage in stages}
        if "integration" in request:
            request["integration"] = dict(step=request["integration"], inertia=binary("inertia"))
        request["buffers"] = self.as_dict()
        return request

    def publish_suffixes(self, sim):
        """Update only the seven sensors' site frames and 75 moving geometries."""
        import warp as wp

        for key, count in MOVING.items():
            wp.to_torch(getattr(sim.wp_data, key))[:, -count:].copy_(self.data[key])
