// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Shared floating-tree mechanics, diagnostics and entity publication.
//! Importers convert their own coordinate and naming conventions at the boundary.
use anyhow::{Context, Result, ensure};
use glam::{DMat3, DQuat, DVec3};

pub mod assembly;
pub mod assets;
mod closure;
mod colliders;
pub mod coordinates;
mod geometry;
pub mod glb;
pub mod literal;
mod modelica;
pub mod numbers;
pub mod package;
mod preview;
pub mod report;
mod scene_mesh;
pub mod sensors;
pub mod stl;
mod thumbnail;
mod tree;

pub type SpatialInertia = [[f64; 6]; 6];

pub fn orientation([w, x, y, z]: [f64; 4]) -> Result<DQuat> {
    let q = DQuat::from_xyzw(x, y, z, w);
    ensure!(
        q.length().is_finite() && q.length() > 0.,
        "invalid rotation"
    );
    Ok(q.normalize())
}

/// Express a center-of-mass tensor about the body origin, angular rows first.
pub fn spatial_inertia(mass: f64, center: DVec3, tensor: DMat3) -> Result<SpatialInertia> {
    ensure!(
        mass > 0. && mass.is_finite() && center.is_finite() && tensor.is_finite(),
        "expected a positive mass, finite center and inertia"
    );
    ensure!(
        tensor.x_axis.x > 0.
            && tensor.x_axis.x * tensor.y_axis.y > tensor.x_axis.y * tensor.y_axis.x
            && tensor.determinant() > 0.,
        "expected a positive definite inertia"
    );
    let skew = DMat3::from_cols(
        center.cross(DVec3::X),
        center.cross(DVec3::Y),
        center.cross(DVec3::Z),
    );
    let angular = tensor + mass * skew * skew.transpose();
    let mut result = [[0.; 6]; 6];
    for i in 0..3 {
        for j in 0..3 {
            result[i][j] = angular.col(j)[i];
            result[i][j + 3] = mass * skew.col(j)[i];
            result[j + 3][i] = result[i][j + 3];
        }
        result[i + 3][i + 3] = mass;
    }
    ensure!(
        result.iter().flatten().all(|v| v.is_finite()),
        "spatial inertia overflow"
    );
    Ok(result)
}

pub fn principal_inertia(
    mass: f64,
    center: [f64; 3],
    q: DQuat,
    diagonal: [f64; 3],
) -> Result<SpatialInertia> {
    let r = DMat3::from_quat(q);
    spatial_inertia(
        mass,
        center.into(),
        r * DMat3::from_diagonal(diagonal.into()) * r.transpose(),
    )
    .context("invalid principal moments")
}
