// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Weld in the body frame, then calculate principal axes and constraint
//! weights from the home-pose mass matrix of the reduced system.
use super::{PARENT, Plant};
use anyhow::{Context, Result, ensure};
use glam::{DMat3, DQuat, DVec3};
use nalgebra::{DMatrix, Matrix3};
use rumoca_import_robot::{
    assembly::{Mass, Pose},
    literal::constant,
};

#[derive(Clone, Copy)]
pub(super) struct Composite {
    pub(super) kg: f64,
    first: DVec3,
    about_origin: DMat3,
}

impl Default for Composite {
    fn default() -> Self {
        Self {
            kg: 0.,
            first: DVec3::ZERO,
            about_origin: DMat3::ZERO,
        }
    }
}

fn shift(x: DVec3) -> DMat3 {
    DMat3::IDENTITY * x.length_squared() - DMat3::from_cols(x * x.x, x * x.y, x * x.z)
}

impl Composite {
    pub(super) fn add(&mut self, m: &Mass, p: Pose) -> Result<()> {
        p.validate()?;
        let x = p.transform(m.center);
        let r = DMat3::from_quat(p.rotation);
        self.kg += m.kg;
        self.first += m.kg * x;
        self.about_origin += r * m.tensor * r.transpose() + m.kg * shift(x);
        Ok(())
    }
    fn center(&self) -> DVec3 {
        self.first / self.kg
    }
    fn tensor(&self) -> DMat3 {
        self.about_origin - self.kg * shift(self.center())
    }
    fn principal(&self) -> Result<([f64; 3], [f64; 4])> {
        let data = self.tensor();
        let eig = Matrix3::from_column_slice(&data.to_cols_array()).symmetric_eigen();
        let mut r = DMat3::from_cols_slice(eig.eigenvectors.as_slice());
        if r.determinant() < 0. {
            r.x_axis = -r.x_axis;
        }
        let values = DVec3::from_slice(eig.eigenvalues.as_slice());
        let rotation = DQuat::from_mat3(&r).normalize();
        let m = DMat3::from_quat(rotation);
        ensure!(
            values.min_element() > 0.
                && (m * DMat3::from_diagonal(values) * m.transpose()).abs_diff_eq(data, 1e-10),
            "invalid principal inertia"
        );
        let [x, y, z, w] = rotation.to_array();
        Ok((values.to_array(), [w, x, y, z]))
    }
}

fn home(plant: &Plant) -> (DMatrix<f64>, Vec<DMatrix<f64>>) {
    let body = plant.forward(Pose::IDENTITY, &[0.; 29]);
    let mut mass = DMatrix::zeros(35, 35);
    let mut translations = Vec::new();
    for (i, b) in plant.bodies.iter().enumerate() {
        let center = body[i].transform(b.center());
        let r = DMat3::from_quat(body[i].rotation);
        let inertia = Matrix3::from_column_slice(&(r * b.tensor() * r.transpose()).to_cols_array());
        let mut v = DMatrix::zeros(3, 35);
        let mut w = DMatrix::zeros(3, 35);
        for k in 0..3 {
            v[(k, k)] = 1.;
            w[(k, k + 3)] = 1.;
            v.column_mut(k + 3)
                .copy_from_slice(&DMat3::IDENTITY.col(k).cross(center).to_array());
        }
        let mut a = i;
        while a != 0 {
            let direction = body[a].rotation * plant.hinges[a - 1].axis;
            w.column_mut(a + 5).copy_from_slice(&direction.to_array());
            v.column_mut(a + 5)
                .copy_from_slice(&direction.cross(center - body[a].position).to_array());
            a = PARENT[a];
        }
        mass += v.transpose() * &v * b.kg + w.transpose() * inertia * w;
        translations.push(v);
    }
    for (i, h) in plant.hinges.iter().enumerate() {
        mass[(i + 6, i + 6)] += h.armature;
    }
    (mass, translations)
}

pub(super) fn emit(plant: &Plant, s: &mut String) -> Result<()> {
    let b = plant.bodies;
    constant(s, "bodyMass", &b.map(|x| x.kg))?;
    constant(s, "center", &b.map(|x| x.center().to_array()))?;
    let (principal, orientation): (Vec<_>, Vec<_>) =
        b.iter().map(Composite::principal).collect::<Result<_>>()?;
    constant(s, "principal", &principal)?;
    constant(s, "inertiaOrientation", &orientation)?;
    let (mass, j) = home(plant);
    let inv = mass
        .clone()
        .cholesky()
        .context("invalid articulated mass")?
        .inverse();
    let weights = j
        .iter()
        .map(|v| (v * &inv * v.transpose()).trace() / 3.)
        .collect::<Vec<_>>();
    constant(s, "bodyInvWeight", &weights)?;
    constant(s, "hingeInvWeight", &inv.diagonal().as_slice()[6..])?;
    constant(s, "massTrace", &mass.trace())?;
    Ok(())
}
