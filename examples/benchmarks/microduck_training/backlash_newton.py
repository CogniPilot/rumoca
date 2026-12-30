"""Borrow sparse 3.8.1 Newton arrays without replacing the reference solver."""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

import numpy as np
import torch


def model_arrays(model):
    import warp as wp
    from mujoco_warp._src.types import ConeType, DisableBit, SolverType, TILE_SIZE_JTDAJ_DENSE

    opt = model.opt
    if (not model.is_sparse or model.nv != 34 or model.nv_pad != 48 or TILE_SIZE_JTDAJ_DENSE != 16
            or opt.solver != SolverType.NEWTON or opt.cone != ConeType.PYRAMIDAL
            or opt.disableflags & (DisableBit.CONSTRAINT | DisableBit.WARMSTART)
            or not opt.graph_conditional or not opt.ls_parallel
            or opt.ls_iterations != 50 or opt.iterations != 30
            or np.float32(opt.ls_parallel_min_step) != np.float32(1e-6)):
        raise ValueError("expected the 34-axis sparse warm-started Newton / parallel search")
    # MJWarp clamps the XML tolerance during put_model. Keep the actual array.
    names = ("qM_fullm_j", "qM_mulm_rowadr", "qM_mulm_col", "qM_mulm_madr")
    arrays = {key: wp.to_torch(getattr(model, key)) for key in names}
    arrays["meaninertia"] = wp.to_torch(model.stat.meaninertia)
    arrays["tolerance"] = wp.to_torch(opt.tolerance)
    return arrays


def allocate(bindings, state=None):
    """The solver writes qacc, Ma and active rows. Warm start is input only."""
    data = bindings.data
    if state is not None:
        import warp as wp

        data.update(qfrc_constraint=wp.to_torch(state.qfrc_constraint),
                    solver_niter=wp.to_torch(state.solver_niter),
                    efc_force=wp.to_torch(state.efc.force),
                    efc_state=wp.to_torch(state.efc.state))
    else:
        data.update(qfrc_constraint=torch.empty_like(data["qacc"]),
                    solver_niter=torch.empty_like(data["nefc"]),
                    efc_force=torch.empty_like(data["efc_aref"]),
                    efc_state=torch.empty_like(data["efc_D"], dtype=torch.int32))
    # Keep residuals, directions and the Hessian separate from borrowed state.
    data["newton_rows"] = data["qvel"].new_empty((*data["efc_aref"].shape, 5))
    data["newton_last"] = data["nefc"].new_empty(1)


def capture_solution(path, state, tick):
    for name in ("qfrc_constraint", "solver_niter"):
        np.save(path / f"d{tick}_{name}.npy", getattr(state, name).numpy())
