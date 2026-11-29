//! A package's constant record read by field, in two packages of one base.
//!
//! `Base` declares `constant Data data` and a model that reads `data.MM`;
//! `A` and `B` extend it with their own `data` (the MSL's ideal gases: each
//! `SingleGasNasa` medium its `data`, `BaseProperties` reads `data.MM` and
//! `data.R_s`). A model with a component of each must read each package's
//! own record. It read one of the two for both, which one differing from
//! run to run: air beside methane was computed as methane, or methane as air.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
package TwoLib
  record Data
    Real MM;
    Real c;
  end Data;
  package Datas
    constant Data Air(MM = 1, c = 10);
    constant Data Gas(MM = 2, c = 20);
  end Datas;
  function twice
    input Data d;
    output Real y;
  algorithm
    y := 2*d.MM;
  end twice;
  partial package Base
    constant Data data;
    model Props
      Real y;
      Real z;
    equation
      y = data.MM;
      z = twice(data);
    end Props;
  end Base;
  package A
    extends Base(data = Datas.Air);
  end A;
  package B
    extends Base(data = Datas.Gas);
  end B;
  package C
    extends A;
  end C;
  package D
    extends B(data = Datas.Air);
  end D;
  package BF
    extends B(data(MM = 3));
  end BF;
  package F
    extends BF(data = Datas.Air);
  end F;
  model Use
    replaceable package M = Base;
    M.Props p;
  end Use;
end TwoLib;

model Two
  TwoLib.Use a(redeclare package M = TwoLib.A);
  TwoLib.Use b(redeclare package M = TwoLib.B);
end Two;

model Four
  TwoLib.Use a(redeclare package M = TwoLib.A);
  TwoLib.Use b(redeclare package M = TwoLib.B);
  TwoLib.Use c(redeclare package M = TwoLib.C);
  TwoLib.Use d(redeclare package M = TwoLib.D);
end Four;

model Covered
  TwoLib.Use f(redeclare package M = TwoLib.F);
end Covered;
"#;

fn values<const N: usize>(model: &str, names: [&str; N]) -> [f64; N] {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "two.mo")
        .unwrap_or_else(|error| panic!("{model}: {error:#}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..Default::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model}: {error}"));
    names.map(|name| {
        let column = result
            .names
            .iter()
            .position(|n| n == name)
            .unwrap_or_else(|| panic!("no {name} in {:?}", result.names));
        *result.data[column].last().expect("a sample")
    })
}

/// Each component its own package's record, by field and as a whole, every
/// time (which package won depended on a hash map's order: compiled often).
#[test]
fn each_component_reads_its_own_package_s_constant_record() {
    for round in 0..24 {
        assert_eq!(
            values("Two", ["a.p.y", "b.p.y", "a.p.z", "b.p.z"]),
            [1.0, 2.0, 2.0, 4.0],
            "round {round}"
        );
    }
}

/// MLS 3.7 section 7.2.4: an outer modification wins over an inner one. `D`
/// extends `B(data = Datas.Air)` and `B` extends `Base(data = Datas.Gas)`, so
/// `D`'s `data` is `Air`, by field and as a whole record. `C` extends `A` and
/// keeps `A`'s `Air`, and `A` and `B` keep their own.
#[test]
fn an_outer_extends_modification_wins_over_an_inner_one() {
    let names = [
        "a.p.y", "b.p.y", "c.p.y", "d.p.y", "a.p.z", "b.p.z", "c.p.z", "d.p.z",
    ];
    assert_eq!(
        values("Four", names),
        [1.0, 2.0, 1.0, 1.0, 2.0, 4.0, 2.0, 2.0]
    );
}

/// An outer whole-record modification also wins over an inner modification
/// of one of the record's fields: `F` extends `BF(data = Datas.Air)` and `BF`
/// extends `B(data(MM = 3))`, so `F`'s `data` is all of `Air`.
#[test]
fn an_outer_record_modification_wins_over_an_inner_field_modification() {
    assert_eq!(values("Covered", ["f.p.y", "f.p.z"]), [1.0, 2.0]);
}
