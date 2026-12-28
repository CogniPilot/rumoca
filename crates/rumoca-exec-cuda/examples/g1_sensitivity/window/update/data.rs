// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Validate every index before it becomes a device address.

use super::{
    ACTOR_BATCH, ACTOR_STEPS, Batch, CRITIC, EPOCHS, MINIBATCHES, Pool, Ptr, Result, Value, read,
};
use crate::actor_regression::{reflection::check_mirror, rollout::Dense, storage::Inputs};
use std::path::Path;

pub(super) struct Samples<'a, 'd> {
    pool: &'a mut Pool<'d>,
    dir: &'a Path,
    rows: u32,
    completed: Ptr,
}

fn indices(values: &[f32], limit: u32, permutation: bool) -> Result<Vec<u8>> {
    if limit == 0 || (permutation && !values.len().is_multiple_of(limit as usize)) {
        return Err("uneven sample set".into());
    }
    let mut seen = vec![false; limit as usize];
    let mut bytes = Vec::with_capacity(4 * values.len());
    for epoch in values.chunks(limit as usize) {
        if permutation {
            seen.fill(false);
        }
        for &x in epoch {
            let idx = x as u32;
            if x != idx as f32
                || idx >= limit
                || (permutation && std::mem::replace(&mut seen[idx as usize], true))
            {
                return Err("invalid sample index or repeated critic row".into());
            }
            bytes.extend(idx.to_ne_bytes());
        }
    }
    Ok(bytes)
}

impl<'a, 'd> Samples<'a, 'd> {
    pub(super) fn new(dir: &'a Path, pool: &'a mut Pool<'d>, rows: u32) -> Result<Self> {
        let completed = pool.bytes(4)?;
        pool.driver().copy_bytes_h2d(completed, &[0; 4])?;
        Ok(Self {
            pool,
            dir,
            rows,
            completed,
        })
    }

    fn bytes(&mut self, bytes: &[u8]) -> Result<Ptr> {
        let p = self.pool.bytes(bytes.len())?;
        self.pool.driver().copy_bytes_h2d(p, bytes)?;
        Ok(p)
    }
    fn order(&mut self, key: &str, len: u32, permutation: bool) -> Result<Ptr> {
        let xs = read(self.dir, key, len as usize)?;
        self.bytes(&indices(&xs, self.rows, permutation)?)
    }
    fn positive(&mut self, key: &str, len: u32, zero_allowed: bool) -> Result<Ptr> {
        let data = read(self.dir, key, len as usize)?;
        if data.iter().any(|&v| v < 0. || (!zero_allowed && v == 0.)) {
            return Err(format!("invalid {key}").into());
        }
        let p = self.pool.bytes(4 * data.len())?;
        self.pool.driver().copy_h2d(p, &data)?;
        Ok(p)
    }

    fn reflection(&mut self, key: &str, n: u32) -> Result<Ptr> {
        let xs = read(self.dir, key, n as usize)?;
        let perm: Vec<_> = xs.iter().map(|&v| v as i32).collect();
        if perm.iter().zip(xs).any(|(&i, v)| i as f32 != v) {
            return Err("non-integer reflection index".into());
        }
        check_mirror(&perm)?;
        let bytes: Vec<_> = perm.into_iter().flat_map(i32::to_ne_bytes).collect();
        self.bytes(&bytes)
    }

    fn features(&mut self, key: &str, n: u32) -> Result<Inputs> {
        Ok(Inputs {
            pool: self.pool.bytes(2 * self.rows as usize * n as usize)?,
            map: self.reflection(key, n)?,
        })
    }

    pub(super) fn actor(&mut self, actor: &Dense) -> Result<Batch> {
        let [goals, _, history, actions] = actor.dimensions();
        let rows = self.rows as usize;
        Ok(Batch {
            history: self.features("history_map", history)?,
            goals: self.features("goal_map", goals)?,
            ids: self.order("actor_ids", ACTOR_STEPS * ACTOR_BATCH, false)?,
            rates: self.positive("actor_rates", ACTOR_STEPS, true)?,
            completed: self.completed,
            weight: self.pool.bytes(4 * rows)?,
            paired: self.pool.bytes(4 * rows)?,
            target: self.pool.bytes(4 * rows * actions as usize)?,
            scale: self.positive("scale", actions, false)?,
            mirror: self.reflection("action_map", actions)?,
        })
    }

    pub(super) fn value(&mut self) -> Result<Value> {
        Ok(Value {
            features: self.pool.bytes(2 * self.rows as usize * CRITIC)?,
            ids: self.order("critic_ids", self.rows * EPOCHS, true)?,
            rates: self.positive("critic_rates", EPOCHS * MINIBATCHES, true)?,
            completed: self.completed,
            targets: self.pool.bytes(4 * self.rows as usize)?,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn minibatch_indices_require_the_declared_sampling_mode() {
        assert!(indices(&[0., 1., 1., 0.], 2, true).is_ok());
        assert!(indices(&[0., 0.], 2, true).is_err());
        assert!(indices(&[0., 0., 0.], 2, false).is_ok());
        assert!(indices(&[0.], 2, true).is_err());
        for x in [1.5, -1., 2., f32::NAN] {
            assert!(indices(&[x], 2, false).is_err());
        }
    }
}
