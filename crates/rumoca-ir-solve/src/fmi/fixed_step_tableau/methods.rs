// Generated from Rumoca.DifferentialEquations.FixedStepMethods by numerics_codegen.

use super::{Butcher, Definition};

pub(super) const CLASSICAL: Butcher = Butcher {
    abscissae: &[0.0, 0.5, 0.5, 1.0],
    rows: &[&[], &[0.5], &[0.0, 0.5], &[0.0, 0.0, 1.0]],
    weights: &[0.16666666666666666, 0.3333333333333333, 0.3333333333333333, 0.16666666666666666],
    end_stage: Some(3),
    extension_order: 3,
};

pub(super) const EULER: Butcher = Butcher {
    abscissae: &[0.0],
    rows: &[&[]],
    weights: &[1.0],
    end_stage: None,
    extension_order: 1,
};

pub(super) const HEUN: Butcher = Butcher {
    abscissae: &[0.0, 1.0],
    rows: &[&[], &[1.0]],
    weights: &[0.5, 0.5],
    end_stage: Some(1),
    extension_order: 2,
};

pub(super) const MIDPOINT: Butcher = Butcher {
    abscissae: &[0.0, 0.5],
    rows: &[&[], &[0.5]],
    weights: &[0.0, 1.0],
    end_stage: None,
    extension_order: 1,
};

pub(super) const METHODS: &[Definition] = &[
    Definition { name: "Classical", order: 4, primary: true, table: CLASSICAL },
    Definition { name: "Euler", order: 1, primary: true, table: EULER },
    Definition { name: "Heun", order: 2, primary: true, table: HEUN },
    Definition { name: "Midpoint", order: 2, primary: false, table: MIDPOINT },
];
