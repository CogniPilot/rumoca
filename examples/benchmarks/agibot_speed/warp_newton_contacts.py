# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Capture a compact rigid contact view of each pinned Warp solver snapshot."""

from mujoco_warp._src import constraint
from mujoco_warp._src.types import ConeType, ConstraintType, DisableBit, ObjType
import numpy as np

from reference import STEPS


class ContactRows:
    def __init__(self, model, data):
        if model.opt.cone != ConeType.PYRAMIDAL or model.flg_adhesion or model.nflex or model.flg_surfacevel:
            raise RuntimeError("Expected rigid pyramidal contact rows")
        kernel = constraint._efc_contact_update(ConeType.PYRAMIDAL, False, False)
        stride = constraint.efc_threads_per_world(STEPS, data.njmax, data.qvel.device, kernel, num_waves=1)
        self.constants = {
            "contact_stride": np.int32(stride),
            "contact_reference_safe": not (int(model.opt.disableflags) & DisableBit.REFSAFE),
            "contact_ratio": model.opt.impratio_invsqrt.numpy(),
            "contact_body_weight": model.body_invweight0.numpy()[0],
            "contact_geom_body": model.geom_bodyid.numpy(),
            "contact_body_weld": model.body_weldid.numpy(),
        }
        if (model.ntendon or model.eq_connect_adr.size != 6
                or not np.all(model.eq_objtype.numpy() == ObjType.BODY.value)
                or model.jnt_limited_ball_adr.size
                or int(model.opt.disableflags) & (DisableBit.FRICTIONLOSS | DisableBit.LIMIT | DisableBit.EQUALITY)):
            raise RuntimeError("Expected SONIC 089 body loops, dry friction and scalar limits")
        for name in ("eq_obj1id", "eq_obj2id", "eq_connect_adr", "jnt_limited_slide_hinge_adr"):
            self.constants[name] = getattr(model, name).numpy()
        for name in ("eq_solref", "eq_solimp", "eq_data", "dof_solref", "dof_solimp", "dof_invweight0",
                     "dof_frictionloss", "jnt_solref", "jnt_solimp", "jnt_range", "jnt_margin"):
            values, = getattr(model, name).numpy()
            self.constants[name] = values

    def snapshot(self, data, inputs):
        begin = int(inputs["ne"] + inputs["nf"] + inputs["nl"])
        end = int(inputs["nefc"])
        assert 0 <= begin <= end <= data.njmax
        assert np.all(np.isin(inputs["type"][begin:end], (
            int(ConstraintType.CONTACT_PYRAMIDAL), int(ConstraintType.CONTACT_FRICTIONLESS),
        )))
        ids = inputs["id"][begin:end]
        assert np.all(ids >= 0)
        count = int(data.nacon.numpy()[0])
        assert 0 <= count <= data.naconmax
        available = data.contact.worldid[:count].numpy() if count else np.empty(0, dtype="<i4")
        contacts = np.flatnonzero(available == 0)
        assert contacts.size <= data.njmax
        inverse = np.searchsorted(contacts, ids)
        assert np.array_equal(contacts[inverse], ids)
        slots = np.full(data.njmax, -1, dtype="<i4")
        slots[begin:end] = inverse
        result = {"contact_slots": slots, "contact_count": np.int32(contacts.size)}
        result["eq_active"] = data.eq_active[0:1].numpy()[0].astype("<i4")
        for name in ("Jqvel", "pos", "margin", "vel"):
            result[f"contact_row_{name}"] = getattr(data.efc, name)[0:1].numpy()[0]
        if contacts.size:
            start, stop = int(contacts[0]), int(contacts[-1]) + 1
            local = contacts - start
            address = data.contact.efc_address[start:stop].numpy()[local]
            for slot, rows in enumerate(address):
                np.testing.assert_array_equal(rows[rows >= 0], np.flatnonzero(slots == slot))
        for name, width, dtype in (
            ("dist", 1, "<f4"), ("includemargin", 1, "<f4"), ("dim", 1, "<i4"),
            ("geom", 2, "<i4"), ("friction", 5, "<f4"), ("solref", 2, "<f4"),
            ("solimp", 5, "<f4"), ("pos", 3, "<f4"), ("frame", 9, "<f4"), ("type", 1, "<i4"),
            ("geomcollisionid", 1, "<i4"),
        ):
            output = np.zeros((data.njmax, width), dtype=dtype)
            if contacts.size:
                buffer = getattr(data.contact, name)[start:stop].numpy()
                output[:contacts.size] = buffer[local].reshape(-1, width)
            result[f"contact_{name}"] = output.ravel()
        return result
