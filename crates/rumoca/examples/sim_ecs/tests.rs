use super::*;
use rumoca_phase_parse::parse_to_ast;

fn inspect_source(body: &str) -> Result<BTreeSet<String>> {
    let text = format!(
        r#"
            package Rumoca
                package Simulation
                    package Core partial model Entity annotation(__rumoca(ECS="entity")); end Entity; partial connector PartialComponent constant Integer version; annotation(__rumoca(ECS="component")); end PartialComponent; end Core;
                    package Robotics model EarthWorld annotation(__rumoca(ECS="world")); end EarthWorld; partial model PartialSystem outer EarthWorld world; annotation(__rumoca(ECS="system")); end PartialSystem; end Robotics;
                end Simulation;
            end Rumoca;
            {body}"#
    );
    let mut tree = ast::ClassTree::from_parsed(parse_to_ast(&text, "pack.mo")?);
    tree.source_map.add("pack.mo", &text);
    let lookup = rumoca_phase_resolve::resolve_lookup(ast::ParsedTree::new(tree));
    let (_, mut errors) = interfaces(lookup.tree(), None)?;
    if let Err(failure) = lookup.complete() {
        for d in failure.diagnostics().iter().filter(|d| d.is_error()) {
            assert!(
                matches!(d.code.as_deref(), Some("ER051" | "ER052" | "ER053")),
                "{d:?}"
            );
            errors.insert(d.message.to_string());
        }
    }
    Ok(errors)
}

#[test]
fn checks_inherited_interfaces_even_without_a_placement() -> Result<()> {
    let errors = inspect_source(
        r#"
            model Solver Real value; end Solver;
            model Base Real hidden; end Base;
            model Device
                extends Rumoca.Simulation.Core.Entity;
                extends Base;
                Solver worldModel;
            end Device;
            model Derived extends Device; end Derived;
            model Unrelated Real free; end Unrelated;
        "#,
    )?;
    assert_eq!(errors.len(), 2, "{errors:?}");
    assert!(errors.iter().any(|e| e.contains("Base.hidden")));
    assert!(errors.iter().any(|e| e.contains("Device.worldModel")));
    Ok(())
}

#[test]
fn permits_ports_configuration_services_and_private_implementations() -> Result<()> {
    let errors = inspect_source(
        r#"
            model Physics Real value; end Physics;
            connector Port input Real u; end Port;
            model Host
              extends Rumoca.Simulation.Robotics.PartialSystem;
              outer Physics service;
              parameter Real gain=1;
              constant Real offset=0;
              Port port;
              input Real command;
              output Real measurement;
            protected
              extends Physics;
              Physics internal;
              Real scratch;
            end Host;
        "#,
    )?;
    assert!(errors.is_empty(), "{errors:?}");
    Ok(())
}

#[test]
fn display_binding_must_be_public_on_both_implementations() -> Result<()> {
    let errors = inspect_source(
        r#"
            package Example
              package Entities
                package Boat
                  model Dial parameter String outputName; end Dial;
                  model Controls
                    parameter Dial speed(outputName="system.speed[1]");
                    parameter Dial trim(outputName="system.trim");
                  end Controls;
                  partial model Base
                    extends Rumoca.Simulation.Robotics.PartialSystem;
                    output Real speed[2];
                  end Base;
                  model System extends Base;
                    output Real trim;
                  end System;
                  package Reduced
                    model System extends Base;
                    protected
                      Real trim;
                    end System;
                  end Reduced;
                end Boat;
              end Entities;
            end Example;
        "#,
    )?;
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert!(
        errors
            .iter()
            .any(|e| e.contains("system.trim") && e.contains("Reduced.System"))
    );
    Ok(())
}

#[test]
fn inherited_panels_can_traverse_public_port_and_output_fields_only() -> Result<()> {
    let errors = inspect_source(
        r#"
            package Example
              package Entities
                package Boat
                  record Data Real speed; end Data;
                  connector Bus Real draft; end Bus;
                  model Gauge parameter String outputName; end Gauge;
                  partial model Instruments
                    parameter Gauge log(outputName="system.motion.speed");
                    parameter Gauge sensor(outputName="system.readings.draft");
                    parameter Gauge stale(outputName="system.motion.missing");
                    parameter Gauge internal(outputName="system.internal.speed");
                  end Instruments;
                  model Controls extends Instruments; end Controls;
                  model System
                    extends Rumoca.Simulation.Robotics.PartialSystem;
                    output Data motion;
                    Bus readings;
                  protected
                    Data internal;
                  end System;
                end Boat;
              end Entities;
            end Example;
        "#,
    )?;
    assert_eq!(errors.len(), 2, "{errors:?}");
    assert!(errors.iter().any(|s| s.contains("system.motion.missing")));
    assert!(errors.iter().any(|s| s.contains("system.internal.speed")));
    Ok(())
}

#[test]
fn component_pair_needs_compatible_fields_and_revision() -> Result<()> {
    let errors = inspect_source(
        r#"
            package Sample
                connector PressurePort
                    extends Rumoca.Simulation.Core.PartialComponent(version=1);
                    parameter Integer n=3;
                    input Real flux[n](each unit="m/s");
                    input Integer count;
                    output Real t(unit="s");
                    output Real values[4];
                    output Real extra;
                end PressurePort;
                connector PressureSlot
                    extends Rumoca.Simulation.Core.PartialComponent(version=2);
                    parameter Integer n=3;
                    output Real flux[n](each unit="m/s");
                    input Integer count;
                    input Real t(unit="min");
                    input Real values[5];
                    input Integer stale;
                end PressureSlot;
                connector OrphanSlot
                    extends Rumoca.Simulation.Core.PartialComponent(version=1);
                    input Real power;
                end OrphanSlot;
            end Sample;
        "#,
    )?;
    for want in [
        "version",
        "count",
        "values",
        "extra",
        "stale",
        "OrphanPort",
        "Slot.t ",
    ] {
        assert!(
            errors.iter().any(|e| e.contains(want)),
            "{want} in {errors:?}"
        );
    }
    assert_eq!(errors.len(), 7, "{errors:?}");
    Ok(())
}

#[test]
fn a_bound_observation_cannot_become_an_input_at_another_fidelity() -> Result<()> {
    let errors = inspect_source(
        r#"
            package Example package Entities package Boat
              model Controls parameter String speed="system.speed"; end Controls;
              model System
                extends Rumoca.Simulation.Robotics.PartialSystem;
                output Real speed;
              end System;
              package Fast
                model System
                  extends Rumoca.Simulation.Robotics.PartialSystem;
                  input Real speed;
                end System;
              end Fast;
            end Boat; end Entities; end Example;
        "#,
    )?;
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert!(
        errors
            .iter()
            .any(|e| e.contains("system.speed") && e.contains("Fast.System"))
    );
    Ok(())
}
