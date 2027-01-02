use super::*;

fn write_source_root_file(path: &std::path::Path, contents: &str) {
    if let Some(parent) = path.parent() {
        std::fs::create_dir_all(parent).expect("mkdirs");
    }
    std::fs::write(path, contents).expect("write source-root file");
}

fn write_dependency_source_root(root: &std::path::Path) {
    write_source_root_file(&root.join("package.mo"), "package Lib\nend Lib;\n");
    write_source_root_file(
        &root.join("Base.mo"),
        "within Lib;\nmodel Base\n  Real x;\nend Base;\n",
    );
    write_source_root_file(
        &root.join("Derived.mo"),
        "within Lib;\nmodel Derived\n  Base base;\nend Derived;\n",
    );
}

fn index_dependency_source_root_with_cache(
    session: &mut Session,
    cache_dir: &std::path::Path,
    source_root_dir: &std::path::Path,
) -> SourceRootLoadReport {
    session.load_source_root_tolerant_with_cache_dir_for_tests(
        "external::Lib",
        SourceRootKind::External,
        source_root_dir,
        None,
        Some(cache_dir),
    )
}

fn strict_model_closure(session: &mut Session, model_name: &str) -> ReachableModelClosure {
    let (plan, _) = session
        .build_resolution_plan_for_strict_compile()
        .expect("strict compile tree should build");
    session.reachable_model_closure_query(
        plan.tree(),
        ResolveBuildMode::StrictCompileRecovery,
        model_name,
    )
}

fn strict_model_closure_cache_key(
    session: &mut Session,
    model_name: &str,
) -> ReachableModelClosureCacheKey {
    ReachableModelClosureCacheKey::new(
        session
            .model_key_query(model_name)
            .expect("model key should resolve"),
        ResolveBuildMode::StrictCompileRecovery,
    )
}

#[test]
fn reachable_model_closure_query_collects_dependency_closure() {
    let mut session = Session::default();
    session
        .add_document(
            "base.mo",
            "package Lib\n  model Base\n    Real x;\n  end Base;\nend Lib;\n",
        )
        .expect("base should parse");
    session
        .add_document(
            "derived.mo",
            "within Lib;\nmodel Derived\n  Base base;\nend Derived;\n",
        )
        .expect("derived should parse");
    session
        .add_document(
            "other.mo",
            "package Other\n  model Unused\n    Real z;\n  end Unused;\nend Other;\n",
        )
        .expect("other should parse");

    let closure = strict_model_closure(&mut session, "Lib.Derived");
    assert_eq!(
        closure.reachable_classes,
        vec!["Lib.Derived".to_string(), "Lib.Base".to_string()],
        "closure query should track the requested model and its reachable class dependencies"
    );
    assert_eq!(
        closure.compile_targets(),
        vec!["Lib.Derived".to_string()],
        "strict closure planning should compile only the requested model root"
    );
}

#[test]
fn reachable_model_closure_query_cache_stays_warm_for_unrelated_edits_and_rebuilds_for_dependencies()
 {
    let mut session = Session::default();
    session
        .add_document(
            "base.mo",
            "package Lib\n  model Base\n    Real x;\n  end Base;\nend Lib;\n",
        )
        .expect("base should parse");
    session
        .add_document(
            "derived.mo",
            "within Lib;\nmodel Derived\n  Base base;\nend Derived;\n",
        )
        .expect("derived should parse");
    session
        .add_document("other.mo", "model Other\n  Real y;\nend Other;\n")
        .expect("other should parse");

    let initial = strict_model_closure(&mut session, "Lib.Derived");
    assert_eq!(
        initial.reachable_classes,
        vec!["Lib.Derived".to_string(), "Lib.Base".to_string()]
    );

    let cache_key = strict_model_closure_cache_key(&mut session, "Lib.Derived");
    session
        .query_state
        .resolved
        .reachable_model_closures
        .get_mut(&cache_key)
        .expect("closure query should be cached")
        .closure = ReachableModelClosure {
        reachable_classes: vec!["SENTINEL".to_string()],
        compile_target: Ok("Lib.Derived".to_string()),
    };

    let parse_error = session.update_document(
        "other.mo",
        "model Other\n  Real y;\n  Real q;\nend Other;\n",
    );
    assert!(parse_error.is_none(), "unrelated edit should remain valid");

    let warm = strict_model_closure(&mut session, "Lib.Derived");
    assert_eq!(
        warm.reachable_classes,
        vec!["SENTINEL".to_string()],
        "unrelated edits should preserve the cached model-closure artifact"
    );

    let parse_error = session.update_document(
        "base.mo",
        "package Lib\n  model Base\n    Real x;\n    Real w;\n  end Base;\nend Lib;\n",
    );
    assert!(parse_error.is_none(), "dependency edit should remain valid");

    let rebuilt = strict_model_closure(&mut session, "Lib.Derived");
    assert_eq!(
        rebuilt.reachable_classes,
        vec!["Lib.Derived".to_string(), "Lib.Base".to_string()],
        "dependency edits should rebuild the reachable model closure"
    );
    assert_eq!(
        rebuilt.compile_targets(),
        vec!["Lib.Derived".to_string()],
        "rebuild should keep strict compile targets scoped to the requested model"
    );
}

#[test]
fn warm_source_root_restore_keeps_reachable_model_closure_warm_for_unchanged_targets() {
    let temp = tempfile::tempdir().expect("tempdir");
    let source_root_dir = temp.path().join("Lib");
    let cache_dir = temp.path().join("cache");
    write_dependency_source_root(&source_root_dir);

    let mut first = Session::default();
    let first_report =
        index_dependency_source_root_with_cache(&mut first, &cache_dir, &source_root_dir);
    assert_eq!(
        first_report.cache_status,
        Some(crate::source_roots::SourceRootCacheStatus::Miss),
        "initial load should populate the source-root cache",
    );

    let mut second = Session::default();
    let second_report =
        index_dependency_source_root_with_cache(&mut second, &cache_dir, &source_root_dir);
    assert_eq!(
        second_report.cache_status,
        Some(crate::source_roots::SourceRootCacheStatus::Hit),
        "warm reopen should reuse the outer parsed source-root snapshot",
    );

    let (plan, _) = second
        .build_resolution_plan_for_strict_compile()
        .expect("strict compile tree should build after warm reopen");
    second
        .query_state
        .resolved
        .dependency_fingerprints
        .strict_compile_recovery
        .as_mut()
        .expect("warm reopen should hydrate strict dependency inputs")
        .replace_class_dependencies_for_test(
            "Lib.Derived",
            vec!["Lib.Base".to_string(), "Lib.Extra".to_string()],
        );

    let first_closure = second.reachable_model_closure_query(
        plan.tree(),
        ResolveBuildMode::StrictCompileRecovery,
        "Lib.Derived",
    );
    assert_eq!(
        first_closure.reachable_classes,
        vec![
            "Lib.Derived".to_string(),
            "Lib.Base".to_string(),
            "Lib.Extra".to_string(),
        ],
        "warm reopen should build the reachable-model closure from the hydrated dependency graph inputs"
    );
    assert_eq!(
        first_closure.compile_targets(),
        vec!["Lib.Derived".to_string()],
        "warm reopen should keep strict compile targets scoped to the requested model"
    );

    let cache_key = strict_model_closure_cache_key(&mut second, "Lib.Derived");
    second
        .query_state
        .resolved
        .reachable_model_closures
        .get_mut(&cache_key)
        .expect("closure query should be cached after the first warm-reopen query")
        .closure = ReachableModelClosure {
        reachable_classes: vec!["SENTINEL".to_string()],
        compile_target: Ok("Lib.Derived".to_string()),
    };

    let warm = second.reachable_model_closure_query(
        plan.tree(),
        ResolveBuildMode::StrictCompileRecovery,
        "Lib.Derived",
    );
    assert_eq!(
        warm.reachable_classes,
        vec!["SENTINEL".to_string()],
        "unchanged targets should keep the reachable-model closure warm after warm reopen"
    );
}

#[test]
fn reachable_model_closure_follows_redeclared_package_members() {
    // MLS §7.3: a lookup written against a replaceable package slot cannot be
    // bound by Resolve, because the class occupying the slot is chosen by a
    // redeclaration. Strict pruning must still keep every member such a lookup
    // can select, otherwise the pruned tree loses the nested function and
    // record the instantiated model needs.
    let mut session = Session::default();
    session
        .add_document(
            "redeclared_package.mo",
            r#"
package P
  partial package PartialRotation
    replaceable record Orientation
      Real interfaceMarker[0];
    end Orientation;

    replaceable function first
      input Orientation element;
      output Real y;
    end first;
  end PartialRotation;

  package Quaternion
    extends PartialRotation;

    redeclare record extends Orientation
      Real q[4];
    end Orientation;

    redeclare function first
      input Orientation element;
      output Real y;
    algorithm
      y := element.q[1];
    end first;
  end Quaternion;

  package Generic
    replaceable package Rotation = Quaternion
      constrainedby PartialRotation;

    record Element
      Real position[3];
      Rotation.Orientation rotation;
    end Element;

    function product
      input Element left;
      output Real y;
    algorithm
      y := Rotation.first(left.rotation);
    end product;
  end Generic;

  package Concrete
    extends Generic(redeclare package Rotation = Quaternion);
  end Concrete;

  model Probe
    parameter Concrete.Element left;
    Real x(start = 0.0, fixed = true);
  equation
    der(x) = Concrete.product(left);
  end Probe;
end P;
"#,
        )
        .expect("redeclared package fixture should parse");

    let closure = strict_model_closure(&mut session, "P.Probe");

    for expected in [
        "P.Quaternion.first",
        "P.PartialRotation.first",
        "P.Quaternion.Orientation",
        "P.PartialRotation.Orientation",
    ] {
        assert!(
            closure
                .reachable_classes
                .iter()
                .any(|name| name == expected),
            "strict closure must retain `{expected}` reached through the redeclared package: {:?}",
            closure.reachable_classes
        );
    }
}

#[test]
fn strict_model_closure_retains_component_redeclare_function_value() {
    // MLS §7.2: the function substituted by a component modifier is looked
    // up where the modifier occurs. Its exact source-ordered identity must keep
    // the function definition in the pruned strict-target Resolve proof.
    let mut session = Session::default();
    session
        .add_document(
            "redeclared_function.mo",
            r#"
package Shapes
  partial function Characteristic
    input Real length = 1;
    output Real x;
  end Characteristic;

  function defaultCharacteristic
    extends Characteristic;
  algorithm
    x := 0;
  end defaultCharacteristic;

  function rectangle
    extends Characteristic;
  algorithm
    x := length;
  end rectangle;

  partial model PartialSurface
    replaceable function surfaceCharacteristic = defaultCharacteristic
      constrainedby Characteristic;
  end PartialSurface;

  model Surface
    extends PartialSurface;
  end Surface;

  model Probe
    Surface surface(
      redeclare function surfaceCharacteristic = rectangle(length = 2));
  end Probe;
end Shapes;
"#,
        )
        .expect("redeclared function fixture should parse");

    let closure = strict_model_closure(&mut session, "Shapes.Probe");
    assert!(
        closure
            .reachable_classes
            .iter()
            .any(|name| name == "Shapes.rectangle"),
        "strict closure must retain the exact redeclared function: {:?}",
        closure.reachable_classes
    );
    assert!(
        closure
            .reachable_classes
            .iter()
            .any(|name| name == "Shapes.PartialSurface.surfaceCharacteristic"),
        "strict closure must retain the inherited redeclare slot: {:?}",
        closure.reachable_classes
    );
    session
        .resolve_strict_target("Shapes.Probe")
        .unwrap_or_else(|_| panic!("pruned strict Resolve must retain the redeclared function"));
}

#[test]
fn a_prepared_strict_plan_serves_compiles_until_the_sources_change() {
    let mut session = Session::default();
    session
        .add_document(
            "lib.mo",
            "package Lib\n  model Base\n    Real x;\n  equation\n    der(x) = -x;\n  end Base;\nend Lib;\n",
        )
        .expect("lib should parse");
    assert!(!session.strict_compile_plan_ready());
    session
        .prepare_strict_compile_plan()
        .expect("the plan should construct");
    assert!(session.strict_compile_plan_ready());
    session
        .compile_model_dae_strict_reachable_uncached_with_recovery("Lib.Base")
        .expect("the prepared plan should compile the model");
    assert!(session.strict_compile_plan_ready());
    let document = session.get_document("lib.mo").expect("loaded source");
    assert!(document.summary_fingerprint.get().is_none());
    assert!(document.body_fingerprints.get().is_none());
    assert!(
        session
            .update_document(
                "lib.mo",
                "package Lib\n  model Base\n    Real y;\n  equation\n    der(y) = -y;\n  end Base;\nend Lib;\n",
            )
            .is_none()
    );
    assert!(!session.strict_compile_plan_ready());
}

#[test]
fn strict_flat_targets_keep_separate_library_dependencies() {
    for order in [["First", "Second", "First"], ["Second", "First", "Second"]] {
        let mut session = Session::default();
        session
            .add_document("Lib/package.mo", "package Lib end Lib;")
            .unwrap();
        session
            .add_document(
                "Lib/Host.mo",
                "within Lib; model Host Real x = time; end Host;",
            )
            .unwrap();
        session
            .add_document(
                "Scenes.mo",
                "model First extends Lib.Host; end First;
             model Second extends Lib.Host; end Second;",
            )
            .unwrap();
        for target in order {
            let flat = session
                .compile_flat_inspected(target, |_| {})
                .unwrap_or_else(|failure| panic!("target {target} after {order:?}: {failure:?}"));
            assert_eq!(flat.variables.len(), 1);
        }
    }
}

#[test]
fn qualified_dependencies_keep_sibling_edits_warm_and_rebuild_relocated_sources() {
    let sources = [
        (
            "P.Root",
            r#"package P
              model S Real y=SIBLING; end S;
              package Constants constant Integer n=COUNT; end Constants;
              model Root import P.Constants.n; Real x[n](each unit="bad volts")=fill(0.0,n); end Root;
            end P;"#,
        ),
        (
            "P.Sub.M",
            r#"package Icons
              model S Real y=SIBLING; end S;
              partial package ExamplesPackage constant Integer n=COUNT; end ExamplesPackage;
            end Icons;
            package P
              extends Icons.ExamplesPackage;
              package Sub model M Real x[n](each unit="bad volts")=fill(0.0,n); end M; end Sub;
            end P;"#,
        ),
        (
            "P.M",
            r#"package A constant Integer n=2; end A;
            package P
              extends A(n=COUNT);
              model S Real y=SIBLING; end S;
              model M Real x[n](each unit="bad volts")=fill(0.0,n); end M;
            end P;"#,
        ),
    ];
    for (model, source) in sources {
        let mut session = Session::new(SessionConfig {
            unit_metadata_policy: UnitMetadataPolicy::Warn,
            ..SessionConfig::default()
        });
        for (sibling, count, rebuild) in [
            ("3", 2, true),
            ("4", 2, false),
            ("4", 5, true),
            ("4321", 5, true),
        ] {
            let text = source
                .replace("SIBLING", sibling)
                .replace("COUNT", &count.to_string());
            assert!(session.update_document("p.mo", &text).is_none());
            let (compiled, events) =
                recompute_log::capture_recomputes(|| session.compile_model(model).unwrap());
            assert_eq!(
                compiled.flat.variables[&rumoca_core::VarName::new("x")].dims,
                vec![count]
            );
            assert_eq!(
                events
                    .iter()
                    .any(|event| matches!(event.phase, RecomputePhase::Model(_))),
                rebuild,
                "{model} {sibling}: {events:?}"
            );
            let warnings = session.unit_metadata_warnings(model);
            assert_eq!(warnings.len(), 1);
            let span = warnings[0].labels[0].span;
            assert_eq!(&text[span.start.0..span.end.0], "\"bad volts\"");
        }
    }
}

#[test]
fn moving_a_dependency_keeps_the_warning_on_its_current_source() {
    let mut session = Session::new(SessionConfig {
        unit_metadata_policy: UnitMetadataPolicy::Warn,
        ..SessionConfig::default()
    });
    session.add_document("M.mo", "model M C c; end M;").unwrap();
    let source = r#"model C Real x(unit="bad volts")=1; end C;"#;
    for uri in ["C.mo", "lib/C.mo"] {
        session.add_document(uri, source).unwrap();
        session.compile_model("M").unwrap();
        let warnings = session.unit_metadata_warnings("M");
        assert_eq!(warnings.len(), 1);
        assert_eq!(
            warnings[0].labels[0].span.source,
            rumoca_core::SourceId::from_source_name(uri)
        );
        session.remove_document(uri);
    }
}

#[test]
fn strict_import_closure_keeps_the_exposing_alias_and_the_constant_owner() {
    let mut session = Session::default();
    session
        .add_document(
            "alias.mo",
            r#"
        package P
          package C constant Real k=2; end C;
          package Alias=C;
        end P;
        model Root import P.Alias.k; Real x=k; end Root;
        model Broken MissingType x; end Broken;
    "#,
        )
        .unwrap();
    assert!(session.build_resolved().is_err());
    let closure = strict_model_closure(&mut session, "Root");
    for class in ["P.Alias", "P.C"] {
        assert!(
            closure.reachable_classes.iter().any(|name| name == class),
            "{closure:?}"
        );
    }
    assert!(
        session
            .compile_model_strict_reachable_uncached_with_recovery("Root")
            .requested_succeeded()
    );
}
