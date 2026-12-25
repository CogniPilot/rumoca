// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Publish one checked branch layout for all walking worlds.

use super::{
    Arg, BODIES, BRANCHES, Buffers, CudaDriver, JOINTS, POSITIONS, Result, Trace, real, upload32,
};

struct Layout {
    parent: Vec<i32>,
    first: Vec<i32>,
    count: Vec<i32>,
    kinds: Vec<i32>,
    offsets: Vec<i32>,
}

impl Layout {
    fn load(trace: &Trace) -> Result<Self> {
        if trace.ints("body_mocapid", BODIES)? != [-1; BODIES] {
            return Err("unsupported mocap body".into());
        }
        Ok(Self {
            parent: trace.ints("body_parentid", BODIES)?,
            first: trace.ints("body_jntadr", BODIES)?,
            count: trace.ints("body_jntnum", BODIES)?,
            kinds: trace.ints("jnt_type", JOINTS)?,
            offsets: trace.ints("jnt_qposadr", JOINTS)?,
        })
    }

    fn joint(&self, body: usize) -> Result<[i32; 3]> {
        if self.count[body] == 0 {
            return Ok([0, -1, 0]);
        }
        let id = self.first[body];
        if self.count[body] != 1 || !(0..JOINTS as i32).contains(&id) {
            return Err("unsupported walking body joint".into());
        }
        let kind = self.kinds[id as usize];
        let start = self.offsets[id as usize];
        let width = match kind {
            0 => 7,
            3 => 1,
            _ => return Err("expected free or hinge joint".into()),
        };
        if !(0..=POSITIONS as i32 - width).contains(&start) {
            return Err("invalid coordinate range".into());
        }
        Ok([id, kind, start])
    }

    fn entry(
        &self,
        parent: i32,
        id: i32,
        bodies: &mut [bool; BODIES],
        joints: &mut [bool; JOINTS],
    ) -> Result<[i32; 5]> {
        let body = usize::try_from(id)?;
        if body == 0 || self.parent.get(body) != Some(&parent) {
            return Err("branch is not a root-to-leaf path".into());
        }
        let [joint, kind, start] = self.joint(body)?;
        let publish = !std::mem::replace(&mut bodies[body], true);
        if publish && kind >= 0 && std::mem::replace(&mut joints[joint as usize], true) {
            return Err("duplicate walking joint".into());
        }
        Ok([id, joint, kind, start, i32::from(publish)])
    }

    fn schedule(&self, starts: &[i32], branches: &[i32]) -> Result<Vec<i32>> {
        let mut owners = [false; BODIES];
        let mut joints = [false; JOINTS];
        let mut entries = Vec::new();
        if starts.len() != BRANCHES + 1
            || starts[0] != 0
            || starts[BRANCHES] != branches.len() as i32
        {
            return Err("invalid branch bounds".into());
        }
        for pair in starts.windows(2) {
            let path = branches
                .get(usize::try_from(pair[0])?..usize::try_from(pair[1])?)
                .ok_or("invalid branch range")?;
            let mut parent = 0;
            for &id in path {
                entries.extend(self.entry(parent, id, &mut owners, &mut joints)?);
                parent = id;
            }
        }
        if owners[1..].contains(&false) || joints.contains(&false) {
            return Err("incomplete walking branches".into());
        }
        Ok(entries)
    }
}

pub(super) fn arguments(batch: &Buffers, driver: &CudaDriver, trace: &Trace) -> Result<Vec<Arg>> {
    use Arg::{Address, Unsigned};
    let starts = trace.ints("body_branch_start", BRANCHES + 1)?;
    let branches = trace.ints("body_branches", 19)?;
    let schedule = Layout::load(trace)?.schedule(&starts, &branches)?;
    let input = |name, n| real(driver, &trace.reals(name, n)?);
    Ok(vec![
        Address(upload32(driver, &starts)?),
        Address(upload32(driver, &schedule)?),
        Address(batch.qpos),
        Address(input("qpos0", POSITIONS)?),
        Address(input("body_pos", BODIES * 3)?),
        Address(input("body_quat", BODIES * 4)?),
        Address(input("jnt_pos", JOINTS * 3)?),
        Address(input("jnt_axis", JOINTS * 3)?),
        Address(batch.xpos),
        Address(batch.xquat),
        Address(batch.xanchor),
        Address(batch.xaxis),
        Address(batch.status),
        Address(batch.cursor),
        Unsigned(batch.worlds as u32),
    ])
}

#[cfg(test)]
mod tests {
    use super::*;

    const STARTS: [i32; 5] = [0, 1, 7, 13, 19];
    const BRANCH: [i32; 19] = [
        1, 2, 3, 4, 5, 6, 7, 2, 8, 9, 10, 11, 12, 2, 13, 14, 15, 16, 17,
    ];

    fn walking() -> Layout {
        Layout {
            parent: vec![0, 0, 0, 2, 3, 4, 5, 6, 2, 8, 9, 10, 11, 2, 13, 14, 15, 16],
            first: [-1, -1].into_iter().chain(0..16).collect(),
            count: [0, 0].into_iter().chain([1; 16]).collect(),
            kinds: [0].into_iter().chain([3; 15]).collect(),
            offsets: [0].into_iter().chain(7..22).collect(),
        }
    }

    #[test]
    fn repeated_free_body_is_computed_three_times_but_published_once() {
        let schedule = walking().schedule(&STARTS, &BRANCH).unwrap();
        let rows = schedule.as_chunks::<5>().0;
        assert_eq!(rows[0], [1, 0, -1, 0, 1]);
        assert_eq!(rows[1], [2, 0, 0, 0, 1]);
        assert_eq!(rows[7], [2, 0, 0, 0, 0]);
        assert_eq!(rows[13], [2, 0, 0, 0, 0]);
        assert_eq!(rows[18], [17, 15, 3, 21, 1]);
    }

    #[test]
    fn rejects_missing_or_malformed_branches_before_launch() {
        let mut layout = walking();
        assert!(layout.schedule(&STARTS[..4], &BRANCH).is_err());
        assert!(layout.schedule(&[0, 1, 7, 13, 18], &BRANCH[..18]).is_err());
        assert!(layout.schedule(&[0, 1, 6, 13, 19], &BRANCH).is_err());
        layout.offsets[0] = 16;
        assert!(layout.schedule(&STARTS, &BRANCH).is_err());
    }
}
