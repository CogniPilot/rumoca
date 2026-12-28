// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::Result;

pub(crate) fn check_mirror(perm: &[i32]) -> Result<()> {
    let width = u32::try_from(perm.len())?;
    for (i, &target) in perm.iter().enumerate() {
        let j = target.unsigned_abs();
        if j == 0 || j > width || perm[j as usize - 1] != (i as i32 + 1) * target.signum() {
            return Err("expected signed involution for mirror input".into());
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn a_reflection_is_its_own_inverse() {
        assert!(check_mirror(&[-2, -1, 3]).is_ok());
        for bad in [[2, -1, 3], [2, 3, 1], [1, 0, 3], [1, 2, i32::MIN]] {
            assert!(check_mirror(&bad).is_err());
        }
    }
}
