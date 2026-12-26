// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Publish closed-loop, dry friction and joint limit rows from the resident pose.

use super::{
    BODIES, ContactFrames, Layout, Outputs,
    allocation::{GroupTables, Words, exact},
};
use crate::{
    Arg::{self, Address},
    BLOCK, CUdeviceptr, CudaGraphStage, DOFS, ROWS, Result, Routing, SPARSE, Source, SparseBuffers,
    State, compare,
    iteration::Kernel,
    resident::{JOINTS, QPOS},
    row_cells, world_count, worlds,
};

const CONNECTIONS: usize = 6;
const LIMITED: usize = 35;

pub(crate) fn enabled(source: &Source<'_>) -> bool {
    source.root.join("joint_rows.cubin").is_file()
}

pub(crate) fn always_constrained(source: &Source<'_>) -> Result<bool> {
    // A positive dry friction loss produces a row independent of pose and contacts.
    Ok(enabled(source)
        && source
            .words::<4>("dof_frictionloss", DOFS)?
            .into_iter()
            .any(|word| f32::from_le_bytes(word) > 0.0))
}

pub(crate) struct Counts {
    pub(crate) equalities: CUdeviceptr,
    pub(crate) frictions: CUdeviceptr,
    pub(crate) limits: CUdeviceptr,
}

impl Counts {
    pub(crate) fn allocate(source: &Source<'_>) -> Result<Self> {
        let count = |name| {
            if enabled(source) {
                source.output(world_count())
            } else {
                source.upload(&source.words::<4>(name, world_count())?, 0)
            }
        };
        Ok(Self {
            equalities: count("ne")?,
            frictions: count("nf")?,
            limits: if source.root.join("contact_rows.cubin").is_file() {
                count("nl")?
            } else {
                0
            },
        })
    }
}

pub(crate) fn allocate_sparse(
    source: &Source<'_>,
    routing: &Routing,
    layout: Option<&Layout>,
) -> Result<SparseBuffers> {
    if !super::allocation::enabled(source) || !super::live_jacobian(source) || layout.is_none() {
        return Err("live non-contact rows require the complete contact allocator".into());
    }
    let starts = Words::blank(source, row_cells())?;
    let widths = Words::blank(source, row_cells())?;
    let columns = Words::blank(source, world_count() * SPARSE + DOFS)?;
    let counts = Words::blank(source, world_count())?;
    Ok(SparseBuffers {
        jacobian: source.output(world_count() * SPARSE + DOFS)?,
        columns: columns.wide,
        columns_word: columns.word,
        width: widths.wide,
        width_word: widths.word,
        start: starts.word,
        start_wide: starts.wide,
        active: counts.wide,
        active_word: counts.word,
        groups: GroupTables::upload(source, routing, layout)?,
    })
}

pub(super) struct Replay<'a> {
    pub(super) routing: &'a Routing,
    ids: CUdeviceptr,
    friction: Words,
    kernels: [Kernel; 3],
}

struct Bindings<'a, 'device> {
    source: &'a Source<'device>,
    frames: ContactFrames,
    sparse: &'a SparseBuffers,
    groups: &'a GroupTables,
    counts: &'a Counts,
    pose: crate::euler::Pose,
    timestep: Arg,
    safe: Arg,
    outputs: Vec<Arg>,
}

impl<'a> Replay<'a> {
    pub(super) fn prepare(
        source: &Source<'_>,
        routing: &'a Routing,
        state: &State,
        sparse: &SparseBuffers,
        frames: Option<ContactFrames>,
        outputs: &Outputs,
    ) -> Result<Option<Self>> {
        if !enabled(source) {
            return Ok(None);
        }
        validate(source)?;
        let groups = sparse.groups()?;
        let ids = source.output(row_cells())?;
        let bindings = Bindings {
            source,
            frames: frames.ok_or("joint rows require resident body velocities")?,
            sparse,
            groups,
            counts: &routing.counts,
            pose: state.pose.ok_or("joint rows require a live pose")?,
            timestep: source.field::<4>("euler_timestep", 1)?,
            safe: Arg::Boolean(source.words::<1>("contact_reference_safe", 1)?[0] == [1]),
            outputs: vec![
                Address(sparse.columns_word),
                Address(sparse.columns),
                Address(sparse.jacobian),
                Address(state.rows.kind),
                Address(ids),
                Address(outputs.position),
                Address(outputs.margin),
                Address(state.rows.diagonal),
                Address(outputs.velocity),
                Address(state.rows.reference),
                Address(state.rows.friction),
                Address(outputs.status),
                Arg::Unsigned(worlds()),
            ],
        };
        let connect = source
            .device
            .load_cubin(&source.root.join("connect_rows.cubin"))?;
        let joints = source
            .device
            .load_cubin(&source.root.join("joint_rows.cubin"))?;
        let (entry, grid, block) = if source.root.join("warp_contact_pack").try_exists()?
            && source
                .device
                .has_function(connect, "SonicConnectRowsWarp")?
        {
            (
                "SonicConnectRowsWarp",
                [worlds().div_ceil(32), CONNECTIONS as u32, 1],
                32,
            )
        } else {
            (
                "SonicConnectRows",
                [(worlds() * CONNECTIONS as u32).div_ceil(BLOCK), 1, 1],
                BLOCK,
            )
        };
        let kernels = [
            Kernel::bind(
                source,
                connect,
                entry,
                (grid, [block, 1, 1], 0),
                bindings.connect()?,
                &[],
            )?,
            Kernel::linear(
                source,
                joints,
                "SonicFrictionRows",
                DOFS as u32,
                BLOCK,
                bindings.friction()?,
                &[0],
            )?,
            Kernel::linear(
                source,
                joints,
                "SonicLimitRows",
                LIMITED as u32,
                BLOCK,
                bindings.limits()?,
                &[1],
            )?,
        ];
        Ok(Some(Self {
            routing,
            ids,
            friction: groups.friction,
            kernels,
        }))
    }

    pub(super) fn stages(&self) -> Vec<CudaGraphStage<'_>> {
        self.kernels.iter().map(Kernel::stage).collect()
    }

    pub(super) fn compare(&self, source: &Source<'_>, layout: &Layout) -> Result<usize> {
        let counts = &self.routing.counts;
        let mut checked = 0;
        for (name, address) in [
            ("ne", counts.equalities),
            ("nf", counts.frictions),
            ("nl", counts.limits),
        ] {
            checked += compare(source, name, address, 1, |_| 1)?;
        }
        let expected = source.words::<8>("dof_frictionadr", world_count() * DOFS)?;
        exact(source, "friction address", self.friction.wide, &expected)?;
        let narrow: Vec<_> = expected
            .into_iter()
            .map(|word| (i64::from_le_bytes(word) as i32).to_le_bytes())
            .collect();
        exact(
            source,
            "narrow friction address",
            self.friction.word,
            &narrow,
        )?;
        let rows: Vec<_> = (0..world_count())
            .map(|world| layout.non_contact_rows(self.routing, world))
            .collect::<Result<_>>()?;
        let total = compare(source, "id", self.ids, ROWS, |world| rows[world])?;
        println!("Constraint prefix: {total} live equality, friction and limit rows matched");
        Ok(checked + 2 * narrow.len() + 8 * total)
    }
}

impl Bindings<'_, '_> {
    fn offsets(&self) -> [Arg; 4] {
        [
            self.sparse.start,
            self.sparse.start_wide,
            self.sparse.width_word,
            self.sparse.width,
        ]
        .map(Address)
    }

    fn blocks(&self) -> [Arg; 4] {
        [
            self.groups.heads.word,
            self.groups.heads.wide,
            self.groups.widths.word,
            self.groups.widths.wide,
        ]
        .map(Address)
    }

    fn connect(&self) -> Result<Vec<Arg>> {
        let f = self.frames;
        let field = |name, size| self.source.field::<4>(name, size);
        let mut args = vec![
            Address(f.roots),
            field("contact_body_weld", BODIES)?,
            Address(f.dof_count),
            Address(f.dof_start),
            field("contact_body_weight", BODIES * 2)?,
            field("jnt_type", JOINTS)?,
            field("jnt_dofadr", JOINTS)?,
            field("dof_bodyid", DOFS)?,
            field("dof_jntid", DOFS)?,
            Address(f.dof_parent),
            field("body_isdofancestor", BODIES * 64)?,
            field("eq_obj1id", CONNECTIONS)?,
            field("eq_obj2id", CONNECTIONS)?,
            field("eq_solref", CONNECTIONS * 2)?,
            field("eq_solimp", CONNECTIONS * 5)?,
            field("eq_data", CONNECTIONS * 12)?,
            field("eq_connect_adr", CONNECTIONS)?,
            Address(self.source.fixed_input("eq_active", CONNECTIONS)?),
            Address(self.pose.velocity),
            Address(f.positions),
            Address(f.orientations),
            Address(f.centers),
            Address(f.axes),
            Address(f.velocities),
            Address(f.derivatives),
            self.timestep.clone(),
            self.safe.clone(),
            Address(self.counts.equalities),
        ];
        args.extend(self.offsets());
        args.extend(self.blocks());
        args.extend_from_slice(&self.outputs);
        Ok(args)
    }

    fn friction(&self) -> Result<Vec<Arg>> {
        let field = |name, size| self.source.field::<4>(name, size);
        let mut args = vec![
            field("dof_frictionloss", DOFS)?,
            field("dof_invweight0", DOFS)?,
            field("dof_solref", DOFS * 2)?,
            field("dof_solimp", DOFS * 5)?,
            Address(self.pose.velocity),
            self.timestep.clone(),
            self.safe.clone(),
            Address(self.counts.equalities),
            Address(self.counts.frictions),
            Address(self.groups.friction.word),
            Address(self.groups.friction.wide),
        ];
        args.extend(self.offsets());
        args.extend_from_slice(&self.outputs);
        Ok(args)
    }

    fn limits(&self) -> Result<Vec<Arg>> {
        let prefix = self
            .groups
            .prefix
            .as_ref()
            .ok_or("missing sparse prefix output")?;
        let field = |name, size| self.source.field::<4>(name, size);
        let mut args = vec![
            field("jnt_limited_slide_hinge_adr", LIMITED)?,
            field("jnt_qposadr", JOINTS)?,
            field("jnt_dofadr", JOINTS)?,
            field("jnt_range", JOINTS * 2)?,
            field("jnt_margin", JOINTS)?,
            field("dof_invweight0", DOFS)?,
            field("jnt_solref", JOINTS * 2)?,
            field("jnt_solimp", JOINTS * 5)?,
            Address(self.pose.position),
            Address(self.pose.velocity),
            self.timestep.clone(),
            self.safe.clone(),
            Address(self.counts.equalities),
            Address(self.counts.frictions),
            Address(self.counts.limits),
            Address(prefix.rows),
            Address(prefix.groups),
        ];
        args.extend(self.blocks());
        args.extend(self.offsets());
        args.extend_from_slice(&self.outputs);
        Ok(args)
    }
}

fn validate(source: &Source<'_>) -> Result<()> {
    for (name, cells, end) in [
        ("eq_obj1id", CONNECTIONS, BODIES),
        ("eq_obj2id", CONNECTIONS, BODIES),
        ("eq_active", crate::rollout::STEPS * CONNECTIONS, 2),
        ("dof_bodyid", DOFS, BODIES),
        ("dof_jntid", DOFS, JOINTS),
        ("jnt_qposadr", JOINTS, QPOS),
        ("jnt_dofadr", JOINTS, DOFS),
    ] {
        if source
            .words::<4>(name, cells)?
            .into_iter()
            .any(|word| u32::from_le_bytes(word) as usize >= end)
        {
            return Err(format!("invalid joint constraint index in {name}").into());
        }
    }
    let mut connect = source.words::<4>("eq_connect_adr", CONNECTIONS)?;
    connect.sort_unstable();
    if connect
        .iter()
        .enumerate()
        .any(|(i, &word)| u32::from_le_bytes(word) as usize != i)
    {
        return Err("body equality indices must be a permutation".into());
    }
    let kinds = source.words::<4>("jnt_type", JOINTS)?;
    let mut seen = [false; JOINTS];
    for word in source.words::<4>("jnt_limited_slide_hinge_adr", LIMITED)? {
        let j = u32::from_le_bytes(word) as usize;
        if j >= JOINTS
            || std::mem::replace(&mut seen[j], true)
            || !matches!(i32::from_le_bytes(kinds[j]), 2 | 3)
        {
            return Err("invalid limited hinge/slide joint".into());
        }
    }
    Ok(())
}
