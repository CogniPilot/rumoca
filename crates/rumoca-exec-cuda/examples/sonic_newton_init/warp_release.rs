// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind one reference release to collision, kinematics and integration.

use crate::{Result, resident_limits::Config};
use std::{fs, io::ErrorKind, path::Path};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum WarpRelease {
    Warp41,
    Warp42,
}

impl WarpRelease {
    pub(crate) fn for_run(options: &Config) -> Result<Self> {
        let capture = match options.mjlab_update.as_slice() {
            [] => return Ok(Self::Warp41),
            [_, capture, _] => capture,
            _ => return Err("invalid MJLab update arguments".into()),
        };
        let release = Self::read(capture)?;
        if let Some(sampling) = &options.mjlab_check_sampling {
            release.require_match(Self::read(sampling)?)?;
        }
        let version = match release {
            Self::Warp41 => "4.1.0 compatibility",
            Self::Warp42 => "4.2.0",
        };
        println!("MJLab reference uses MuJoCo Warp {version}");
        Ok(release)
    }

    fn read(root: &Path) -> Result<Self> {
        let path = root.join("mujoco_warp.txt");
        match fs::symlink_metadata(&path) {
            Ok(m) if m.is_file() && m.len() <= 6 => Self::parse(&fs::read(&path)?),
            Err(e) if e.kind() == ErrorKind::NotFound && root.is_dir() => {
                // The original MJLab recorder accepted only 4.2.0.
                println!(
                    "Unmarked legacy MJLab capture {} assumes MuJoCo Warp 4.2.0",
                    root.display()
                );
                Ok(Self::Warp42)
            }
            Ok(_) => Err(format!("invalid MJLab release marker {}", path.display()).into()),
            Err(e) => Err(e.into()),
        }
    }

    fn parse(marker: &[u8]) -> Result<Self> {
        match marker {
            b"4.1.0" | b"4.1.0\n" => Ok(Self::Warp41),
            b"4.2.0" | b"4.2.0\n" => Ok(Self::Warp42),
            _ => Err("expected MuJoCo Warp 4.1.0 or 4.2.0 in mujoco_warp.txt".into()),
        }
    }

    fn require_match(self, sampling: Self) -> Result<()> {
        if self != sampling {
            return Err(
                "MJLab policy and sampling captures use different MuJoCo Warp releases".into(),
            );
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::WarpRelease::{self, Warp41, Warp42};

    #[test]
    fn reject_mixed_and_unknown_warp_releases() {
        for (marker, expected) in [("4.1.0", Warp41), ("4.2.0", Warp42)] {
            assert_eq!(WarpRelease::parse(marker.as_bytes()).unwrap(), expected);
            let line = format!("{marker}\n");
            let sampling = WarpRelease::parse(line.as_bytes()).unwrap();
            assert!(expected.require_match(sampling).is_ok());
        }
        assert!(Warp41.require_match(Warp42).is_err());
        assert!(Warp42.require_match(Warp41).is_err());
        for marker in ["", "4.1", "4.1.1", "4.3.0", "4.1.0\0"] {
            assert!(WarpRelease::parse(marker.as_bytes()).is_err());
        }
    }
}
