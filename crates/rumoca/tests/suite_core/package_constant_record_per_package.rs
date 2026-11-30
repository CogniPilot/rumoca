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
    constant Data Pos = Data(2, 20);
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
  package PB
    extends Base(data = Datas.Pos);
  end PB;
  package PF
    extends PB(data(MM = 5));
  end PF;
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

model Direct
  TwoLib.Use g(redeclare package M = TwoLib.G);
  Real y = TwoLib.G.data.MM;
  Real z = TwoLib.twice(TwoLib.G.data);
end Direct;

model Positional
  TwoLib.Use pf(redeclare package M = TwoLib.PF);
end Positional;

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

/// A component of a package reads the record the package itself holds: the
/// merge an instance of `G` makes and the one `G` makes agree, read through
/// the component (`g.p`) and through the package (`TwoLib.G.data`).
#[test]
fn a_component_and_its_package_read_the_same_modified_record() {
    assert_eq!(
        values("Direct", ["g.p.y", "y", "g.p.z", "z"]),
        [5.0, 5.0, 10.0, 10.0]
    );
}

/// A record value written with positional arguments (`Data(2, 20)`, MLS 3.7
/// §12.6) binds the fields in declaration order, so a field modification of
/// it replaces `MM` and keeps `c`.
#[test]
fn an_extends_field_modification_of_a_positional_record_value_gives_that_field() {
    assert_eq!(values("Positional", ["pf.p.y", "pf.p.z"]), [5.0, 10.0]);
}

/// A field modification the record's value cannot take is refused (EF038)
/// rather than giving the field one value and the whole record another: a
/// record with a `final` field is not constructed from its fields in order
/// (the field is not an input, MLS 3.7 §12.6), so its positional arguments
/// are not mapped.
#[test]
fn an_extends_field_modification_that_cannot_be_applied_is_refused() {
    const UNMAPPED: &str = r#"
package L
  record Data
    Real MM;
    final Real b = 1;
    Real c;
  end Data;
  constant Data Pos = Data(2, 20);
  partial package Base
    constant Data data;
    model Props
      Real y;
    equation
      y = data.MM;
    end Props;
  end Base;
  package PB
    extends Base(data = Pos);
  end PB;
  package PF
    extends PB(data(MM = 5));
  end PF;
  model Use
    replaceable package M = Base;
    M.Props p;
  end Use;
end L;

model Unmapped
  L.Use pf(redeclare package M = L.PF);
end Unmapped;
"#;
    let Err(error) = Compiler::new()
        .model("Unmapped")
        .compile_str(UNMAPPED, "unmapped.mo")
    else {
        panic!("the modification cannot be applied, so the model must be refused");
    };
    let message = format!("{error:?}");
    assert!(
        message.contains("EF038") && message.contains("its field `b` is final"),
        "{message}"
    );
}

/// Positional arguments bind the record constructor's inputs in its own order
/// (MLS 3.7 §12.6): an extended record's fields first (`Ext(2, 20)` is
/// `MM = 2, c = 20`), and an argument left out takes the field's default
/// (`Def(2)` keeps `c = 20`), and positional arguments come before named ones
/// (`Def(2, c = 30)`, read unmodified too). Each gives the modified field and keeps the
/// others, by field and as a whole record.
#[test]
fn positional_record_values_of_extended_and_defaulted_records_take_the_modified_field() {
    const POSITIONAL: &str = r#"
package L
  record Base0
    Real MM;
  end Base0;
  record Ext
    extends Base0;
    Real c;
  end Ext;
  record Def
    Real MM;
    Real c = 20;
  end Def;
  constant Ext E = Ext(2, 20);
  constant Def D = Def(2);
  constant Def DM = Def(2, c = 30);
  function sumE
    input Ext d;
    output Real y;
  algorithm
    y := d.MM + d.c;
  end sumE;
  function sumD
    input Def d;
    output Real y;
  algorithm
    y := d.MM + d.c;
  end sumD;
  partial package BE
    constant Ext data;
    model P
      Real y;
      Real z;
    equation
      y = data.MM;
      z = sumE(data);
    end P;
  end BE;
  partial package BD
    constant Def data;
    model P
      Real y;
      Real z;
    equation
      y = data.MM;
      z = sumD(data);
    end P;
  end BD;
  package E1
    extends BE(data = E);
  end E1;
  package E2
    extends E1(data(MM = 5));
  end E2;
  package D1
    extends BD(data = D);
  end D1;
  package D2
    extends D1(data(MM = 5));
  end D2;
  package M1
    extends BD(data = DM);
  end M1;
  package M2
    extends M1(data(MM = 5));
  end M2;
  model UE
    replaceable package M = BE;
    M.P p;
  end UE;
  model UD
    replaceable package M = BD;
    M.P p;
  end UD;
end L;

model Both
  L.UE e(redeclare package M = L.E2);
  L.UD d(redeclare package M = L.D2);
  L.UD m(redeclare package M = L.M2);
  L.UD m0(redeclare package M = L.M1);
end Both;
"#;
    assert_eq!(
        values_in(
            POSITIONAL,
            "Both",
            [
                "e.p.y", "e.p.z", "d.p.y", "d.p.z", "m.p.y", "m.p.z", "m0.p.y", "m0.p.z"
            ]
        ),
        [5.0, 25.0, 5.0, 25.0, 5.0, 35.0, 2.0, 32.0]
    );
}

const NAMED_CALLS: &str = r#"
package N
  record Data
    Real MM;
    Real c;
  end Data;
  constant Data Mixed = Data(2, c = 20);
  constant Data Swapped = Data(c = 20, MM = 2);
  partial package Base
    constant Data data;
    model Props
      Real y;
      Real k;
    equation
      y = data.MM;
      k = data.c;
    end Props;
  end Base;
  package MB
    extends Base(data = Mixed);
  end MB;
  package MF
    extends MB(data(MM = 5));
  end MF;
  package SB
    extends Base(data = Swapped);
  end SB;
  package SF
    extends SB(data(MM = 5));
  end SF;
  model Use
    replaceable package M = Base;
    M.Props p;
  end Use;
end N;

model MixedCall
  N.Use u(redeclare package M = N.MF);
end MixedCall;

model SwappedCall
  N.Use u(redeclare package M = N.SF);
end SwappedCall;
"#;

/// A record value written with positional and named arguments
/// (`Data(2, c = 20)`) keeps the named field under a modification of the
/// positional one, read field by field (it failed to compile before).
#[test]
fn a_mixed_positional_and_named_record_value_keeps_each_field() {
    assert_eq!(
        values_in(NAMED_CALLS, "MixedCall", ["u.p.y", "u.p.k"]),
        [5.0, 20.0]
    );
}

/// A record value with every argument named, in another order than the
/// fields (`Data(c = 20, MM = 2)`), keeps each field under a modification.
#[test]
fn an_all_named_record_value_in_another_order_keeps_each_field() {
    assert_eq!(
        values_in(NAMED_CALLS, "SwappedCall", ["u.p.y", "u.p.k"]),
        [5.0, 20.0]
    );
}

/// A record constant whose field is itself a record, bound with a nested
/// constructor (`W0 = Wrap(a = 1, i = Inner(x = 2))`), gives a nested field
/// read (`wrap.i.x`) and a whole read that field's value. The nested field
/// had no value, so the model failed to compile ("unresolved Flat reference
/// `Datas.W0.i.x`").
#[test]
fn a_nested_field_of_a_package_record_constant_reads_its_value() {
    assert_eq!(values_in(NESTED, "Nested0", ["n.p.y", "n.p.z"]), [2.0, 2.0]);
}

const NESTED: &str = r#"
package T
  record Inner
    Real x;
  end Inner;
  record Wrap
    Real a;
    Inner i;
  end Wrap;
  package Datas
    constant Wrap W0 = Wrap(a = 1, i = Inner(x = 2));
  end Datas;
  function xOf
    input Wrap w;
    output Real y;
  algorithm
    y := w.i.x;
  end xOf;
  partial package NBase
    constant Wrap wrap;
    model NProps
      Real y;
      Real z;
    equation
      y = wrap.i.x;
      z = xOf(wrap);
    end NProps;
  end NBase;
  package N1
    extends NBase(wrap = Datas.W0);
  end N1;
  package N2
    extends N1(wrap(i(x = 9)));
  end N2;
  package N3
    extends N1(wrap(i(x(start = 3))));
  end N3;
  package N4
    extends N1(wrap(i = Inner(x = 9)));
  end N4;
  package N5
    extends N1(wrap(j(x = 9)));
  end N5;
  package N6
    extends N1(wrap(i.x(start = 1)));
  end N6;
  model UseN
    replaceable package M = NBase;
    M.NProps p;
  end UseN;
end T;

model Nested0
  T.UseN n(redeclare package M = T.N1);
end Nested0;

model Nested
  T.UseN n(redeclare package M = T.N2);
end Nested;

model Attribute
  T.UseN n(redeclare package M = T.N3);
end Attribute;

model WholeBinding
  T.UseN n(redeclare package M = T.N4);
end WholeBinding;

model NoSuchField
  T.UseN n(redeclare package M = T.N5);
end NoSuchField;

model MultiPart
  T.UseN n(redeclare package M = T.N6);
end MultiPart;
"#;

/// MLS 3.7 §7.2: a modification of a field of a nested record
/// (`wrap(i(x = 9))`) gives that field its value, by field and as a whole
/// record; an attribute modification of a field (`wrap(i(x(start = 3)))`)
/// gives no value and changes none. The nested target has no declaration of
/// its own, so the nested modification was dropped.
#[test]
fn an_extends_modification_of_a_nested_record_field_gives_that_field() {
    assert_eq!(values_in(NESTED, "Nested", ["n.p.y", "n.p.z"]), [9.0, 9.0]);
    assert_eq!(
        values_in(NESTED, "Attribute", ["n.p.y", "n.p.z"]),
        [2.0, 2.0]
    );
}

/// A nested record field given a whole record value (`wrap(i = Inner(x =
/// 9))`) takes it, by field and as a whole record: the constructor value was
/// not a constant expression, so the modification was dropped.
#[test]
fn an_extends_modification_binding_a_nested_record_field_whole_gives_that_record() {
    assert_eq!(
        values_in(NESTED, "WholeBinding", ["n.p.y", "n.p.z"]),
        [9.0, 9.0]
    );
}

/// A record modification of a name the record has no field for
/// (`wrap(j(x = 9))`), or of a multi-part target (`wrap(i.x(start = 1))`),
/// is refused (EF038) rather than dropped.
#[test]
fn an_extends_record_modification_of_no_field_or_a_multi_part_target_is_refused() {
    for (model, reason) in [
        ("NoSuchField", "record `Wrap` has no field `j`"),
        ("MultiPart", "a multi-part target `i.x`"),
    ] {
        let Err(error) = Compiler::new()
            .model(model)
            .compile_str(NESTED, "nested.mo")
        else {
            panic!("{model}: the modification cannot be applied, so the model must be refused");
        };
        let message = format!("{error:?}");
        assert!(
            message.contains("EF038") && message.contains(reason),
            "{model}: {message}"
        );
    }
}

/// A nested record value written with positional arguments, alone or mixed
/// with named ones (MLS 3.7 §12.6), binds the record's fields in order, an
/// omitted one taking its default: `wrap(i = Inner(9))` is `x = 9, y = 0`,
/// `wrap(i = Inner(9, y = 1))` is `x = 9, y = 1`, and a declaration's
/// `Wrap(a = 1, i = Inner(2, 3))` is `x = 2, y = 3`, each by field and as a
/// whole record. The mixed value was dropped (the old record read on), and
/// the positional ones failed to compile.
#[test]
fn positional_and_mixed_nested_record_values_bind_their_fields() {
    for (model, expected) in [
        ("TPos", [9.0, 0.0, 9.0]),
        ("TMix", [9.0, 1.0, 10.0]),
        ("TDeclPos", [2.0, 3.0, 5.0]),
    ] {
        assert_eq!(
            values_in(NESTED_POSITIONAL, model, ["n.p.x", "n.p.y", "n.p.s"]),
            expected,
            "{model}"
        );
    }
}

/// A positional record value that leaves out a field with no default cannot
/// be built, so its modification is refused (EF038) rather than dropped.
#[test]
fn a_positional_nested_record_value_missing_a_field_is_refused() {
    let Err(error) = Compiler::new()
        .model("TMissing")
        .compile_str(NESTED_POSITIONAL, "nested_positional.mo")
    else {
        panic!("the record value has no `y`, so the model must be refused");
    };
    let message = format!("{error:?}");
    assert!(message.contains("EF038"), "{message}");
}

const NESTED_POSITIONAL: &str = r#"
package U
  record Inner
    Real x;
    Real y = 0;
  end Inner;
  record Wrap
    Real a;
    Inner i;
  end Wrap;
  package Datas
    constant Wrap W0 = Wrap(a = 1, i = Inner(x = 2, y = 3));
    constant Wrap WP = Wrap(a = 1, i = Inner(2, 3));
  end Datas;
  function sumOf
    input Wrap w;
    output Real s;
  algorithm
    s := w.i.x + w.i.y;
  end sumOf;
  partial package NBase
    constant Wrap wrap;
    model NProps
      Real x;
      Real y;
      Real s;
    equation
      x = wrap.i.x;
      y = wrap.i.y;
      s = sumOf(wrap);
    end NProps;
  end NBase;
  package N1
    extends NBase(wrap = Datas.W0);
  end N1;
  package Pos
    extends N1(wrap(i = Inner(9)));
  end Pos;
  package Mix
    extends N1(wrap(i = Inner(9, y = 1)));
  end Mix;
  record Pair
    Real x;
    Real y;
  end Pair;
  record PWrap
    Real a;
    Pair i;
  end PWrap;
  constant PWrap PW0 = PWrap(a = 1, i = Pair(x = 2, y = 3));
  partial package PBase
    constant PWrap wrap;
    model NProps
      Real x;
    equation
      x = wrap.i.x;
    end NProps;
  end PBase;
  package P1
    extends PBase(wrap = PW0);
  end P1;
  package Missing
    extends P1(wrap(i = Pair(9)));
  end Missing;
  model UseP
    replaceable package M = PBase;
    M.NProps p;
  end UseP;
  package DeclPos
    extends NBase(wrap = Datas.WP);
  end DeclPos;
  model UseN
    replaceable package M = NBase;
    M.NProps p;
  end UseN;
end U;
model TPos
  U.UseN n(redeclare package M = U.Pos);
end TPos;
model TMix
  U.UseN n(redeclare package M = U.Mix);
end TMix;
model TDeclPos
  U.UseN n(redeclare package M = U.DeclPos);
end TDeclPos;
model TMissing
  U.UseP n(redeclare package M = U.Missing);
end TMissing;
"#;
