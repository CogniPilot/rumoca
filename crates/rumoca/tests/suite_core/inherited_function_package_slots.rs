//! A function reads a constant through a package slot of its own package
//! (`In.k`). Called through a package whose extends clause redeclares the
//! slot, it reads the package selected there (MLS §7.3).

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const PACKAGES: &str = "package Common constant Real k = 1; constant Real tenfold = 10*k; constant Real v[2] = {k, 10*k}; end Common;
package New extends Common(k = 5); end New;
package Base
  replaceable package In = Common; replaceable package Beside = Common;
  function g input Real x; output Real y; algorithm y := In.k*x; end g;
  function helped input Real x; output Real y; algorithm y := g(x); end helped;
  function scaled input Real x; output Real y; algorithm y := In.tenfold*x; end scaled;
  function element input Real x; output Real y; algorithm y := In.v[2]*x; end element;
  function beside input Real x; output Real y; algorithm y := (In.k + 100*Beside.k)*x; end beside;
  function outright input Real x; output Real y; algorithm y := (In.k + 100*Common.k)*x; end outright;
end Base;
package D extends Base(redeclare package In = New); end D;
package Short = Base(redeclare package In = New);
package Inherited extends D; end Inherited;
package Other extends Base(redeclare package Beside = New); end Other;
model User replaceable package P = Base; Real y = P.g(1.0); end User;
function called input Real x; output Real y; algorithm y := D.g(x); end called;
";

/// The last value of `y` in the model `Top`.
fn last_y(top: &str) -> f64 {
    let compiled = Compiler::new()
        .model("Top")
        .compile_str(&format!("{PACKAGES}{top}"), "Top.mo")
        .unwrap_or_else(|error| panic!("{top} should compile: {error:?}"));
    let options = SimOptions {
        t_end: 1.0,
        ..SimOptions::default()
    };
    let result = simulate_dae_with_diagnostics(&compiled.dae, &options)
        .unwrap_or_else(|error| panic!("{top} should simulate: {error:?}"));
    assert_eq!(result.times.last(), Some(&1.0));
    let column = result.names.iter().position(|name| name == "y").expect("y");
    *result.data[column].last().expect("a sample of y")
}

/// The redeclared slot answers however the function is reached: outright, by a
/// helper, in another function or through a component's own slot. A slot that
/// is not redeclared, a package named outright and a component that shares the
/// package's name do not change the answer.
#[test]
fn inherited_functions_read_the_packages_an_extends_clause_selects() {
    let mut wrong = Vec::new();
    for (name, top, expected) in [
        ("D.g", "model Top Real y = D.g(1.0); end Top;", 5.0),
        (
            "D.helped",
            "model Top Real y = D.helped(1.0); end Top;",
            5.0,
        ),
        (
            "D.scaled",
            "model Top Real y = D.scaled(1.0); end Top;",
            50.0,
        ),
        (
            "D.element",
            "model Top Real y = D.element(1.0); end Top;",
            50.0,
        ),
        (
            "D.beside",
            "model Top Real y = D.beside(1.0); end Top;",
            105.0,
        ),
        (
            "D.outright",
            "model Top Real y = D.outright(1.0); end Top;",
            105.0,
        ),
        ("Short.g", "model Top Real y = Short.g(1.0); end Top;", 5.0),
        (
            "Inherited.g",
            "model Top Real y = Inherited.g(1.0); end Top;",
            5.0,
        ),
        ("Other.g", "model Top Real y = Other.g(1.0); end Top;", 1.0),
        (
            "Other.beside",
            "model Top Real y = Other.beside(1.0); end Top;",
            501.0,
        ),
        ("Base.g", "model Top Real y = Base.g(1.0); end Top;", 1.0),
        ("called", "model Top Real y = called(1.0); end Top;", 5.0),
        (
            "both",
            "model Top Real y = D.g(1.0) + 100*Base.g(1.0); end Top;",
            105.0,
        ),
        (
            "user D",
            "model Top User u(redeclare package P = D); Real y = u.y; end Top;",
            5.0,
        ),
        ("user", "model Top User u; Real y = u.y; end Top;", 1.0),
        (
            "users",
            "model Top User u(redeclare package P = D); User v; Real y = u.y + 100*v.y; end Top;",
            105.0,
        ),
        (
            "component D",
            "model Top Real D = 2; Real y = .D.g(1.0); end Top;",
            5.0,
        ),
    ] {
        let value = last_y(top);
        if (value - expected).abs() > 1e-9 {
            wrong.push(format!("{name}: {value}, expected {expected}"));
        }
    }
    assert!(wrong.is_empty(), "{wrong:#?}");
}
