//! A record constructor call that omits fields whose defaults need the
//! record's own scope: `y = 2*x` reads the call's `x`, `z = Consts.K` names a
//! constant of the record's package (MLS 3.7 §12.6: an omitted input takes its
//! default, evaluated as in the record). Here the constant record is modified
//! through a package's extends clause, where the positional call was refused
//! (EF038) and the named call lost its omitted fields. Values are
//! OpenModelica's: c.y + c.z = 2*1 + 3 = 5.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
package P
  package Consts
    constant Real K = 3;
  end Consts;
  record R
    Real x;
    Real y = 2*x;
    Real z = Consts.K;
  end R;
end P;
package Base2
  constant P.R c = P.R(5);
end Base2;
package Derived
  extends Base2(c = P.R(1));
end Derived;
package DerivedNamed
  extends Base2(c = P.R(x = 1));
end DerivedNamed;
record R2
  Real x = 1;
  Real y = 2*x;
end R2;
package Base3
  constant R2 c = R2();
end Base3;
package Moved
  extends Base3(c = R2(5));
end Moved;
package MovedNamed
  extends Base3(c = R2(x = 5));
end MovedNamed;
model UseMoved
  Real a = Moved.c.y + 0*time;
end UseMoved;
model UseMovedNamed
  Real a = MovedNamed.c.y + 0*time;
end UseMovedNamed;
model UsePkg
  Real a = Derived.c.y + Derived.c.z + 0*time;
end UsePkg;
model UsePkgNamed
  Real a = DerivedNamed.c.y + DerivedNamed.c.z + 0*time;
end UsePkgNamed;
"#;

fn final_value(model: &str, column: &str) -> f64 {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "RecordScopedDefaults.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.1,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error}"));
    let index = result
        .names
        .iter()
        .position(|name| name == column)
        .unwrap_or_else(|| panic!("{model} has no column {column}"));
    *result.data[index].last().expect("a sample")
}

#[test]
fn a_positional_call_takes_its_omitted_fields_scoped_defaults() {
    assert_eq!(final_value("UsePkg", "a"), 5.0);
}

#[test]
fn a_named_call_takes_its_omitted_fields_scoped_defaults() {
    assert_eq!(final_value("UsePkgNamed", "a"), 5.0);
}

/// A default that reads another field is evaluated with this call's value of
/// that field, never with the field's own default: `R2(x = 5)` gives
/// `y = 2*5 = 10`, not `2*1`.
#[test]
fn a_field_default_reads_the_calls_value_of_another_field() {
    assert_eq!(final_value("UseMoved", "a"), 10.0);
    assert_eq!(final_value("UseMovedNamed", "a"), 10.0);
}
