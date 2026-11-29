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
  function cOf
    input Data d;
    output Real y;
  algorithm
    y := d.c;
  end cOf;
  partial package Base
    constant Data data;
    model Props
      Real y;
      Real z;
      Real w;
      Real v;
    equation
      y = data.MM;
      z = twice(data);
      w = data.c;
      v = cOf(data);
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
  package G
    extends B(data(MM = 5));
  end G;
  package H
    extends G(data(c = 7));
  end H;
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

model Fields
  TwoLib.Use bf(redeclare package M = TwoLib.BF);
  TwoLib.Use g(redeclare package M = TwoLib.G);
end Fields;

model Chain
  TwoLib.Use h(redeclare package M = TwoLib.H);
end Chain;
"#;

fn values<const N: usize>(model: &str, names: [&str; N]) -> [f64; N] {
    values_in(SOURCE, model, names)
}

fn values_in<const N: usize>(source: &str, model: &str, names: [&str; N]) -> [f64; N] {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, "two.mo")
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

/// MLS 3.7 section 7.2: an extends modification of a record constant's field
/// gives that field its value and keeps the record's other fields. `BF`
/// extends `B(data(MM = 3))` and `G` extends `B(data(MM = 5))`, with `B`'s
/// `data` `Gas`: each reads its own `MM`, by field and in the whole record.
#[test]
fn an_extends_field_modification_of_a_record_constant_gives_that_field() {
    assert_eq!(
        values("Fields", ["bf.p.y", "g.p.y", "bf.p.z", "g.p.z"]),
        [3.0, 5.0, 6.0, 10.0]
    );
}

/// A chain of field modifications composes (MLS 3.7 §7.2): `H` extends
/// `G(data(c = 7))`, `G` extends `B(data(MM = 5))` and `B`'s `data` is `Gas`
/// (`MM = 2`, `c = 20`), so `H`'s `data` is `Data(MM = 5, c = 7)`: each field
/// from the level that modified it, by field and in the whole record.
#[test]
fn field_modifications_at_two_levels_of_an_extends_chain_compose() {
    assert_eq!(
        values("Chain", ["h.p.y", "h.p.w", "h.p.z", "h.p.v"]),
        [5.0, 7.0, 10.0, 7.0]
    );
}

/// The record a field modification changes may be a declaration's default
/// rather than an inner clause's value: `Base` declares `data = Gas` and `K`
/// extends `Base(data(MM = 5))`, so `K`'s `data` is `Data(MM = 5, c = 20)`.
#[test]
fn an_extends_field_modification_of_a_declared_default_gives_that_field() {
    const DEFAULTS: &str = r#"
package L
  record Data
    Real MM;
    Real c;
  end Data;
  constant Data Gas(MM = 2, c = 20);
  function twice
    input Data d;
    output Real y;
  algorithm
    y := 2*d.MM;
  end twice;
  partial package Base
    constant Data data = Gas;
    model Props
      Real y;
      Real z;
    equation
      y = data.MM;
      z = twice(data);
    end Props;
  end Base;
  package K
    extends Base(data(MM = 5));
  end K;
  model Use
    replaceable package M = Base;
    M.Props p;
  end Use;
end L;

model Defaults
  L.Use k(redeclare package M = L.K);
end Defaults;
"#;
    assert_eq!(
        values_in(DEFAULTS, "Defaults", ["k.p.y", "k.p.z"]),
        [5.0, 10.0]
    );
}
