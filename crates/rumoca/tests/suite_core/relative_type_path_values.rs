//! MLS 3.7 §5.3: a type name is looked up from the scope that writes it, and
//! the class it finds is the declaration, whatever the spelling. `WithB` gets
//! `Element` through `extends Generic(redeclare package Rotation = RotB)`, so
//! `Element.rotation` has `RotB`'s record, `gain = 10`, whether the model
//! writes `Lie.WithB.Element` (found through the enclosing `Top`) or
//! `Top.Lie.WithB.Element`.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
package Top
  package Lie
    partial package PartialRotation
      replaceable record Orientation
        Real interfaceMarker[0];
      end Orientation;
    end PartialRotation;
    package RotA
      extends Lie.PartialRotation;
      redeclare record extends Orientation
        parameter Real gain = 1;
      end Orientation;
    end RotA;
    package RotB
      extends Lie.PartialRotation;
      redeclare record extends Orientation
        parameter Real gain = 10;
      end Orientation;
    end RotB;
    package Generic
      replaceable package Rotation = Lie.RotA constrainedby Lie.PartialRotation;
      record Element
        Rotation.Orientation rotation;
        Real y;
      end Element;
      function twice
        input Real x;
        output Real y;
      algorithm
        y := 2 * x;
      end twice;
    end Generic;
    package WithB
      extends Lie.Generic(redeclare package Rotation = Lie.RotB);
    end WithB;
  end Lie;
  package Tests
    model Relative "type and function found through the enclosing package"
      Lie.WithB.Element e;
      Real out = e.rotation.gain * e.y;
    equation
      e.y = Lie.WithB.twice(time);
    end Relative;
    model RelativeTypeOnly "only the type names the package"
      Lie.WithB.Element e;
      Real out = e.rotation.gain * e.y;
    equation
      e.y = 2 * time;
    end RelativeTypeOnly;
    model Qualified "the same, fully qualified"
      Top.Lie.WithB.Element e;
      Real out = e.rotation.gain * e.y;
    equation
      e.y = Top.Lie.WithB.twice(time);
    end Qualified;
  end Tests;
end Top;
"#;

/// The same type in every spelling a model can name it with: relative,
/// fully qualified, through an import or a renaming import, inherited from a
/// base in another package, and as an array. `RB` names the default package.
const SPELLINGS: &str = r#"
package Rel "a type named through a package that inherits it (MLS 3.7 sections 5.3, 7.3)"
  package Lie
    partial package PartialRotation
      replaceable record Orientation
        Real interfaceMarker[0];
      end Orientation;
    end PartialRotation;
    package RotA
      extends Lie.PartialRotation;
      redeclare record extends Orientation
        parameter Real gain = 1;
      end Orientation;
    end RotA;
    package RotB
      extends Lie.PartialRotation;
      redeclare record extends Orientation
        parameter Real gain = 10;
      end Orientation;
    end RotB;
    package Generic
      replaceable package Rotation = Lie.RotA constrainedby Lie.PartialRotation;
      record Element
        Rotation.Orientation rotation;
        Real y = 2;
      end Element;
    end Generic;
    package WithB
      extends Lie.Generic(redeclare package Rotation = Lie.RotB);
    end WithB;
  end Lie;
  package Parts
    model Holder
      replaceable Lie.Generic.Element e;
      Real out = e.rotation.gain * e.y;
    end Holder;
    model Base "declares the component with a relative name"
      Lie.WithB.Element e;
    end Base;
  end Parts;
  package Tests
    import Rel.Lie.WithB;
    import B = Rel.Lie.WithB;
    model R1 "relative name"
      Lie.WithB.Element e;
      Real out = e.rotation.gain * e.y;
    end R1;
    model R2 "fully qualified"
      Rel.Lie.WithB.Element e;
      Real out = e.rotation.gain * e.y;
    end R2;
    model R3 "import of the package"
      WithB.Element e;
      Real out = e.rotation.gain * e.y;
    end R3;
    model R4 "renaming import"
      B.Element e;
      Real out = e.rotation.gain * e.y;
    end R4;
    model R5 "component inherited from a base in another package"
      extends Parts.Base;
      Real out = e.rotation.gain * e.y;
    end R5;
    model R6 "array of the type"
      Lie.WithB.Element e[2];
      Real out = e[2].rotation.gain * e[2].y;
    end R6;
    model R7 "component redeclared, new type named relatively"
      Parts.Holder h(redeclare Lie.WithB.Element e);
      Real out = h.out;
    end R7;
    model R8 "component redeclared, new type fully qualified"
      Parts.Holder h(redeclare Rel.Lie.WithB.Element e);
      Real out = h.out;
    end R8;
    model R9 "extends clause redeclares, relative name"
      extends Parts.Holder(redeclare Lie.WithB.Element e);
    end R9;
    model RA "extends clause redeclares, fully qualified"
      extends Parts.Holder(redeclare Rel.Lie.WithB.Element e);
    end RA;
    model RB "the default package, for comparison"
      Lie.Generic.Element e;
      Real out = e.rotation.gain * e.y;
    end RB;
  end Tests;
end Rel;
"#;

/// A type its package declares itself, while the package redeclares the
/// replaceable package the type uses: every spelling sees the redeclaration
/// through the type's enclosing scope.
const OWN_TYPE: &str = r#"
package Rel2 "a type declared in the package it is named through, which redeclares what the type uses"
  package Lie
    partial package PartialRotation
      replaceable record Orientation
        Real interfaceMarker[0];
      end Orientation;
    end PartialRotation;
    package RotA
      extends Lie.PartialRotation;
      redeclare record extends Orientation
        parameter Real gain = 1;
      end Orientation;
    end RotA;
    package RotB
      extends Lie.PartialRotation;
      redeclare record extends Orientation
        parameter Real gain = 10;
      end Orientation;
    end RotB;
    package Base
      replaceable package Rotation = Lie.RotA constrainedby Lie.PartialRotation;
    end Base;
    package Own "declares Element itself; Rotation comes redeclared from Base"
      extends Lie.Base(redeclare package Rotation = Lie.RotB);
      record Element
        Rotation.Orientation rotation;
        Real y = 2;
      end Element;
    end Own;
  end Lie;
  package Tests
    import Rel2.Lie.Own;
    model S1 "relative name"
      Lie.Own.Element e;
      Real out = e.rotation.gain * e.y;
    end S1;
    model S2 "fully qualified"
      Rel2.Lie.Own.Element e;
      Real out = e.rotation.gain * e.y;
    end S2;
    model S3 "import of the package"
      Own.Element e;
      Real out = e.rotation.gain * e.y;
    end S3;
  end Tests;
end Rel2;
"#;

fn simulate_source(source: &str, file: &str, model: &str) -> SimResult {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, file)
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.5),
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error:?}"))
}

#[test]
fn an_inherited_type_has_the_redeclared_package_however_it_is_spelled() {
    let mut wrong = Vec::new();
    for model in [
        "Top.Tests.Relative",
        "Top.Tests.RelativeTypeOnly",
        "Top.Tests.Qualified",
    ] {
        let value = out_at_end(SOURCE, "Top.mo", model);
        if (value - 20.0).abs() > 1e-9 {
            wrong.push(format!("{model}: out = {value}"));
        }
    }
    assert!(
        wrong.is_empty(),
        "out = 20 at time 1 (gain 10 from RotB): {wrong:?}"
    );
}

fn out_at_end(source: &str, file: &str, model: &str) -> f64 {
    let result = simulate_source(source, file, model);
    let column = result
        .names
        .iter()
        .position(|name| name == "out")
        .unwrap_or_else(|| panic!("{model} records out: {:?}", result.names));
    let (time, value) = result
        .times
        .iter()
        .zip(&result.data[column])
        .next_back()
        .expect("the result has samples");
    assert!(
        (*time - 1.0).abs() < 1e-12,
        "{model} ends at time 1, not {time}"
    );
    *value
}

#[test]
fn every_spelling_of_the_type_reaches_the_redeclared_package() {
    let mut wrong = Vec::new();
    for (model, expected) in [
        ("Rel.Tests.R1", 20.0),
        ("Rel.Tests.R2", 20.0),
        ("Rel.Tests.R3", 20.0),
        ("Rel.Tests.R4", 20.0),
        ("Rel.Tests.R5", 20.0),
        ("Rel.Tests.R6", 20.0),
        ("Rel.Tests.RB", 2.0),
    ] {
        let value = out_at_end(SPELLINGS, "Rel.mo", model);
        if (value - expected).abs() > 1e-9 {
            wrong.push(format!("{model}: out = {value}, expected {expected}"));
        }
    }
    assert!(
        wrong.is_empty(),
        "gain 10 from RotB, 1 from RotA: {wrong:?}"
    );
}

#[test]
fn a_type_its_package_declares_sees_the_package_redeclarations_however_it_is_spelled() {
    let mut wrong = Vec::new();
    for model in ["Rel2.Tests.S1", "Rel2.Tests.S2", "Rel2.Tests.S3"] {
        let value = out_at_end(OWN_TYPE, "Rel2.mo", model);
        if (value - 20.0).abs() > 1e-9 {
            wrong.push(format!("{model}: out = {value}"));
        }
    }
    assert!(wrong.is_empty(), "gain 10 from RotB times y = 2: {wrong:?}");
}

/// A redeclaration that names its new type through the package inheriting
/// it, in a component modification (R7, R8) or an extends clause (R9, RA),
/// relative or fully qualified, gives the component that package's
/// redeclarations (MLS §5.3, §7.3).
#[test]
fn a_redeclared_type_reaches_the_package_it_is_named_through() {
    let mut wrong = Vec::new();
    for model in [
        "Rel.Tests.R7",
        "Rel.Tests.R8",
        "Rel.Tests.R9",
        "Rel.Tests.RA",
    ] {
        let value = out_at_end(SPELLINGS, "Rel.mo", model);
        if (value - 20.0).abs() > 1e-9 {
            wrong.push(format!("{model}: out = {value}"));
        }
    }
    assert!(wrong.is_empty(), "gain 10 from RotB times y = 2: {wrong:?}");
}
