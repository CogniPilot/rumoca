//! MLS §7.3, §10.1: a component whose type is spelled through a redeclared
//! package slot (`Medium.State medium`, `Medium.State mediums[2]`) reads that
//! package's constants, with the package's own modifiers replacing the
//! defaults its bases declare (`final smoothModel = true` over the interface's
//! `smoothModel = false`). Every element of an array reads them like a scalar
//! beside it, and the value does not depend on the order the components are
//! declared in, which is the order their scopes are visited. A package a
//! base's extends clause redeclares (`Mid extends Base(redeclare package Sub =
//! Smooth)`) is the one its constants read, unless a clause nearer the
//! package redeclared it first.

use rumoca_ir_ast as ast;
use rumoca_ir_flat as flat;

const SOURCE_NAME: &str = "package-constants-of-the-selected-package.mo";
const SOURCE: &str = r#"
package P
  package Base
    constant Boolean smoothModel = false;
    model State
      Real x;
      Real fromSmooth = 1;
      Real fromBase = 2;
    equation
      if smoothModel then
        x = fromSmooth;
      else
        x = fromBase;
      end if;
    end State;
  end Base;

  package Smooth
    extends Base(final smoothModel = true);
  end Smooth;

  model Holder
    replaceable package Medium = Base;
    Medium.State medium;
  end Holder;

  model Pipe
    replaceable package Medium = Base;
    Medium.State mediums[2];
    Medium.State state;
  end Pipe;

  model SmoothArray
    Pipe pipe(redeclare package Medium = Smooth);
  end SmoothArray;

  model SmoothFirst
    Holder smooth(redeclare package Medium = Smooth);
    Pipe pipe(redeclare package Medium = Smooth);
    Holder rough;
  end SmoothFirst;

  model RoughFirst
    Holder rough;
    Pipe pipe(redeclare package Medium = Smooth);
    Holder smooth(redeclare package Medium = Smooth);
  end RoughFirst;

  model BasePipeFirst
    Pipe pipe;
    Holder smooth(redeclare package Medium = Smooth);
  end BasePipeFirst;

  // The shape of `Modelica.Media.Water.WaterIF97OnePhase_ph`: the constant is
  // declared two packages up, the middle package sets it in its extends and
  // completes the property model with `redeclare model extends`, and the
  // medium sets it `final` in its extends. The boundary's medium is declared in a base class.
  package Interfaces
    partial package PartialTwoPhase
      constant Boolean smoothModel = false;
      replaceable partial model State
        Real x;
        Real fromSmooth = 1;
        Real fromBase = 2;
      end State;
    end PartialTwoPhase;
  end Interfaces;

  package TwoPhaseBase
    extends Interfaces.PartialTwoPhase(smoothModel = false);
    redeclare replaceable model extends State
    equation
      if smoothModel then
        x = fromSmooth;
      else
        x = fromBase;
      end if;
    end State;
  end TwoPhaseBase;

  package OnePhase
    extends TwoPhaseBase(final smoothModel = true);
  end OnePhase;

  partial model PartialBoundary
    replaceable package Medium = Interfaces.PartialTwoPhase;
    Medium.State medium;
  end PartialBoundary;

  model Boundary
    extends PartialBoundary;
  end Boundary;

  model FlowPipe
    replaceable package Medium = Interfaces.PartialTwoPhase;
    Medium.State mediums[3];
  end FlowPipe;

  model OnePhaseLoop
    package Medium = OnePhase;
    Boundary source(redeclare package Medium = Medium);
    FlowPipe pipe(redeclare package Medium = Medium);
    Boundary sink(redeclare package Medium = Medium);
  end OnePhaseLoop;

  // A package redeclared in a middle package's extends clause, read through
  // a package whose own extends clause modifies a constant.
  package Redeclared
    package Rough
      constant Boolean smoothModel = false;
    end Rough;
    package Smooth
      constant Boolean smoothModel = true;
    end Smooth;
    partial package Base
      replaceable package Sub = Rough;
      constant Boolean own = false;
      model State
        Real x;
        Real fromSmooth = 1;
        Real fromBase = 2;
      equation
        if Sub.smoothModel then
          x = fromSmooth;
        else
          x = fromBase;
        end if;
      end State;
    end Base;
    package Mid
      extends Base(redeclare package Sub = Smooth, own = true);
    end Mid;
    package MidOnlyRedeclare
      extends Base(redeclare package Sub = Smooth);
    end MidOnlyRedeclare;
    package ResetOwn
      extends Mid(own = false);
    end ResetOwn;
    package RepeatOwn
      extends Mid(own = true);
    end RepeatOwn;
    package AddOwn
      extends MidOnlyRedeclare(own = true);
    end AddOwn;
    package OuterRough
      extends Mid(redeclare package Sub = Rough, own = true);
    end OuterRough;
    package InnerRough
      extends Base(redeclare package Sub = Rough);
    end InnerRough;
    package NearerSmooth
      extends InnerRough(redeclare package Sub = Smooth);
    end NearerSmooth;
    package NearerSmoothTop
      extends NearerSmooth(own = true);
    end NearerSmoothTop;
    model Holder
      replaceable package Medium = Base;
      Medium.State medium;
    end Holder;

    model RedeclaredInBase
      ResetOwn.State resetOwn;
      RepeatOwn.State repeatOwn;
      AddOwn.State addOwn;
    end RedeclaredInBase;

    model RedeclaredInBaseThroughSlot
      Holder holder(redeclare package Medium = RepeatOwn);
    end RedeclaredInBaseThroughSlot;

    model NearestRedeclare
      OuterRough.State outerRough;
      NearerSmoothTop.State nearerSmooth;
    end NearestRedeclare;
  end Redeclared;
end P;
"#;

fn flatten(model: &str) -> flat::Model {
    let stored = rumoca_phase_parse::parse_to_ast(SOURCE, SOURCE_NAME).expect("fixture parses");
    let mut tree = ast::ClassTree::from_parsed(stored);
    tree.source_map.add(SOURCE_NAME, SOURCE);
    let resolved =
        rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree)).expect("fixture resolves");
    let ast::InstancedTree { tree, mut overlay } =
        rumoca_phase_instantiate::instantiate(resolved, model).expect("fixture instantiates");
    rumoca_phase_typecheck::typecheck_instanced(&tree, &mut overlay, model)
        .expect("fixture typechecks");
    rumoca_phase_flatten::flatten_ref(&tree, &overlay, model).expect("fixture flattens")
}

/// The branch of `State`'s `if smoothModel` selected for the instance `scope`:
/// `true` when its `x` equation reads `fromSmooth`.
fn reads_smooth_branch(model: &flat::Model, scope: &str) -> bool {
    let x = format!("\"{scope}.x\"");
    let smooth = format!("\"{scope}.fromSmooth\"");
    let base = format!("\"{scope}.fromBase\"");
    let selected: Vec<String> = model
        .equations
        .iter()
        .map(|equation| format!("{:?}", equation.residual))
        .filter(|residual| residual.contains(&x))
        .collect();
    let [residual] = selected.as_slice() else {
        panic!("{scope}.x has one equation: {selected:?}");
    };
    assert_ne!(
        residual.contains(&smooth),
        residual.contains(&base),
        "{scope}.x reads exactly one branch: {residual}"
    );
    residual.contains(&smooth)
}

#[test]
fn array_elements_read_the_redeclared_package_constant() {
    let model = flatten("P.SmoothArray");
    for scope in ["pipe.mediums[1]", "pipe.mediums[2]", "pipe.state"] {
        assert!(
            reads_smooth_branch(&model, scope),
            "{scope} reads Base's smoothModel instead of Smooth's final value"
        );
    }
}

#[test]
fn package_constants_do_not_depend_on_declaration_order() {
    for name in ["P.SmoothFirst", "P.RoughFirst"] {
        let model = flatten(name);
        for scope in [
            "smooth.medium",
            "pipe.mediums[1]",
            "pipe.mediums[2]",
            "pipe.state",
        ] {
            assert!(reads_smooth_branch(&model, scope), "{name}: {scope}");
        }
        assert!(!reads_smooth_branch(&model, "rough.medium"), "{name}");
    }
}

#[test]
fn array_elements_of_an_unredeclared_pipe_keep_the_default_package() {
    let model = flatten("P.BasePipeFirst");
    for scope in ["pipe.mediums[1]", "pipe.mediums[2]", "pipe.state"] {
        assert!(!reads_smooth_branch(&model, scope), "{scope}");
    }
    assert!(reads_smooth_branch(&model, "smooth.medium"));
}

#[test]
fn a_final_modifier_replaces_a_default_two_packages_up() {
    let model = flatten("P.OnePhaseLoop");
    for scope in [
        "source.medium",
        "pipe.mediums[1]",
        "pipe.mediums[2]",
        "pipe.mediums[3]",
        "sink.medium",
    ] {
        assert!(
            reads_smooth_branch(&model, scope),
            "{scope} reads PartialTwoPhase's default instead of OnePhase's final value"
        );
    }
}

#[test]
fn a_package_a_base_clause_redeclares_survives_a_modified_extends() {
    let model = flatten("P.Redeclared.RedeclaredInBase");
    for scope in ["resetOwn", "repeatOwn", "addOwn"] {
        assert!(
            reads_smooth_branch(&model, scope),
            "{scope} reads Base's Sub instead of the Smooth its middle package redeclares"
        );
    }
}

#[test]
fn a_package_selected_for_a_slot_reads_the_package_its_base_redeclares() {
    let model = flatten("P.Redeclared.RedeclaredInBaseThroughSlot");
    assert!(
        reads_smooth_branch(&model, "holder.medium"),
        "holder.medium reads Base's Sub instead of the Smooth Mid redeclares"
    );
}

#[test]
fn the_package_redeclaration_nearest_the_package_wins() {
    let model = flatten("P.Redeclared.NearestRedeclare");
    assert!(
        !reads_smooth_branch(&model, "outerRough"),
        "Mid's redeclaration replaced OuterRough's own"
    );
    assert!(
        reads_smooth_branch(&model, "nearerSmooth"),
        "InnerRough's redeclaration replaced NearerSmooth's"
    );
}
