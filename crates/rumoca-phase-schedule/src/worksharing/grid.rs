// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Regroup complete teams of a caller-admitted linear map. The caller owns
//! independence, synchronization scope and the guard on the final team.
//! Only the block partition changes. Each team's logical ID and lanes are
//! invariant, including when a block straddles two instances.

/// A nonempty linear domain with a fixed team size and bounded indices.
#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub struct Domain {
    teams: u32,
    team_size: u32,
}

/// A block partition produced by a checked domain.
#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub struct Partition {
    blocks: u32,
    threads: u32,
}

impl Domain {
    /// Counts are per logical instance. Indices in the kernel may be signed.
    pub fn new(instances: u32, teams_per_instance: u32, team_size: u32) -> Option<Self> {
        let teams = instances.checked_mul(teams_per_instance)?;
        let work = teams.checked_mul(team_size)?;
        if work == 0 || work > i32::MAX as u32 {
            return None;
        }
        Some(Self { teams, team_size })
    }

    pub fn teams(self) -> u32 {
        self.teams
    }

    pub fn team_size(self) -> u32 {
        self.team_size
    }

    /// Require whole teams and a representable *padded* final index.
    pub fn partition(self, threads: u32) -> Option<Partition> {
        if threads == 0 || !threads.is_multiple_of(self.team_size) {
            return None;
        }
        let blocks = self.teams.div_ceil(threads / self.team_size);
        let end = blocks.checked_mul(threads)?;
        (end <= i32::MAX as u32).then_some(Partition { blocks, threads })
    }

    /// Visit each whole-vector partition up to the compiled limit once.
    /// Hardware resource limits can eliminate additional partitions.
    pub fn candidates(self, vector: u32, maximum: u32) -> impl Iterator<Item = Partition> {
        let count = maximum.checked_div(vector).unwrap_or(0);
        (1..=count).filter_map(move |n| self.partition(n * vector))
    }
}

impl Partition {
    pub fn blocks(self) -> u32 {
        self.blocks
    }

    pub fn threads(self) -> u32 {
        self.threads
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn check_coverage(domain: Domain, p: Partition) {
        assert!(p.threads <= 512 && p.threads.is_multiple_of(32));
        let mut visited = vec![0u8; (domain.teams * domain.team_size) as usize];
        let team = domain.team_size;
        for global in 0..p.blocks * p.threads {
            if global / team >= domain.teams {
                continue;
            }
            let (block, local) = (global / p.threads, global % p.threads);
            assert_eq!(global % team, local % team);
            assert_eq!(global / team, block * (p.threads / team) + local / team);
            visited[global as usize] += 1;
        }
        assert!(visited.iter().all(|&n| n == 1));
    }

    #[test]
    fn every_legal_partition_visits_each_lane_once_in_the_same_team() {
        for team in [1, 3, 8, 16, 32, 64] {
            for instances in [1, 3, 31, 33] {
                let domain = Domain::new(instances, 7, team).unwrap();
                let mut choices = domain.candidates(32, 512).peekable();
                assert!(choices.peek().is_some());
                choices.for_each(|p| check_coverage(domain, p));
            }
        }
    }

    #[test]
    fn do_not_split_teams_or_wrap_a_tail_index() {
        assert!(Domain::new(0, 3, 32).is_none());
        assert!(Domain::new(1, 1, 0).is_none());
        assert!(Domain::new(u32::MAX, 2, 1).is_none());
        assert!(Domain::new(1, u32::MAX / 2, 3).is_none());
        let domain = Domain::new(7, 3, 64).unwrap();
        assert!(domain.partition(96).is_none());
        assert!(domain.partition(0).is_none());
        assert_eq!(domain.candidates(0, 1024).count(), 0);
        assert_eq!(domain.candidates(32, 48).count(), 0);
        let last = Domain::new(i32::MAX as u32, 1, 1).unwrap();
        assert!(last.partition(1).is_some());
        assert!(last.partition(2).is_none());
    }

    #[test]
    fn no_power_of_two_or_vendor_assumption() {
        let domain = Domain::new(111, 21, 1).unwrap();
        assert_eq!(
            domain
                .candidates(16, 80)
                .map(Partition::threads)
                .collect::<Vec<_>>(),
            [16, 32, 48, 64, 80]
        );
        assert_eq!(domain.partition(48).unwrap().blocks(), 49);
    }
}
