# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Check the height maps consumed by the Velocity2 prism kernel."""

import torch

from backlash_broadphase import GEOMS, TERRAIN

MAPS = 8
SAMPLES = 80


def validate(types, ids, sizes, rows, cols, starts, heights):
    if (types.shape != (GEOMS,) or ids.shape != (1, GEOMS) or sizes.shape != (MAPS, 4)
            or heights.shape != (MAPS * SAMPLES * SAMPLES,)
            or any(a.shape != (MAPS,) for a in (rows, cols, starts))):
        raise ValueError("Unexpected Velocity2 height field layout")
    if (torch.any(rows != SAMPLES) or torch.any(cols != SAMPLES)
            or torch.any(starts != torch.arange(MAPS, device=starts.device) * SAMPLES**2)):
        raise ValueError("Expected dense row-major height fields")
    if (not torch.isfinite(sizes).all() or torch.any(sizes <= 0)
            or not torch.isfinite(heights).all() or torch.any((heights < 0) | (heights > 1))):
        raise ValueError("Invalid height field scale or normalized samples")
    mapping = torch.where(types[:TERRAIN] == 1, ids[0, :TERRAIN], -1)
    if (torch.any(mapping[types[:TERRAIN] == 1] < 0) or torch.any(mapping >= MAPS)
            or not torch.equal(torch.sort(mapping[mapping >= 0]).values,
                               torch.arange(MAPS, device=mapping.device))):
        raise ValueError("Expected one static geometry for each height field")
    return dict(hfield_mapping=mapping, hfield_size=sizes, hfield_data=heights)


def model_arrays(model):
    import warp as wp

    return validate(*(wp.to_torch(getattr(model, name)) for name in (
        "geom_type", "geom_dataid", "hfield_size", "hfield_nrow", "hfield_ncol",
        "hfield_adr", "hfield_data")))
