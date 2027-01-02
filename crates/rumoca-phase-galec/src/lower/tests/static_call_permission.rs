// SPDX-License-Identifier: Apache-2.0
//! Projection-only permission follows the DAE declarations, never policy labels.

use super::*;
use rumoca_core::InlineAnnotation;
use rumoca_ir_galec::package::{ProductChoice, ScalarizePolicy, StaticCallSource};

fn opt_in() -> EmissionPolicy {
    EmissionPolicy {
        inline: InlinePolicy::All,
        ..EmissionPolicy::reviewable()
    }
}

fn sources(annotation: InlineAnnotation) -> (gast::Block, Vec<StaticCallSource>) {
    let mut map = SourceMap::new();
    let text = "two aggregate functions";
    let id = map.add("helpers.mo", text);
    let at = dae::DaeProvenance::source(Span::from_offsets(id, 0, text.len())).unwrap();
    let model = dae::Dae::construct(map, |model| {
        let ty = model
            .types(|types| types.derived(dae::ValueType::array(dae::ScalarType::Real, [2]), at))?;
        for (name, inline) in [
            ("producer", InlineAnnotation::Unstated),
            ("another", annotation),
        ] {
            model.function(
                dae::FunctionSignature::new(VarName::new(name), [], [ty], at).with_inline(inline),
                |model, reservation| {
                    let out =
                        model.functions(|f| f.output(&reservation, VarName::new("y"), 0, at))?;
                    let mut body = model.functions(|f| f.begin(reservation, at))?;
                    let value = model.expressions(|e| {
                        let one = e.at(at).literal(dae::DaeLiteral::Real(1.0))?;
                        e.at(at).array(vec![one, one])
                    })?;
                    model.functions(|f| f.assign(&mut body, out, value, at))?;
                    model.functions(|f| f.define(body, at))
                },
            )?;
        }
        Ok(())
    })
    .unwrap();
    let projection = model.inspect(|view| {
        let definitions = rumoca_phase_structural::CausalDefinitions::derive(view);
        let mut emission = EmissionFacts::structured();
        emission.policy = opt_in();
        user_functions::reachable::lower_with_products(
            view,
            &definitions,
            HashSet::from([1, 0]),
            emission,
            None,
        )
        .unwrap()
    });
    let mut block = gast::Block::new(gast::Name::ident("Helpers"));
    block.protected = vec![gast::ProtectedEntity {
        kind: gast::ProtectedKind::Constant,
        decl: gast::VariableDeclaration::scalar(
            gast::ScalarType::Real,
            gast::Name::ident("period"),
        ),
        start: Some(gast::Expression::Real(0.01)),
    }];
    block.initialize_from_starts();
    block.protected_functions = projection.functions;
    for (ordinal, helper) in block.protected_functions.iter().enumerate() {
        let mut local = helper.parameters[0].decl.clone();
        local.name = gast::Name::ident(format!("result{ordinal}"));
        block.do_step.statements.push(gast::Spanned::new(
            gast::Statement::Assignment {
                target: gast::Reference::local(local.name.clone()),
                value: gast::Expression::Call(gast::FunctionCall {
                    function: helper.name.clone(),
                    arguments: Vec::new(),
                }),
            },
            helper.span,
        ));
        block.do_step.locals.push(local);
    }
    (block, projection.sources)
}

fn projected(
    block: &gast::Block,
    policy: EmissionPolicy,
    sources: &[StaticCallSource],
) -> AlgorithmCodePackage {
    AlgorithmCodePackage::construct_projection(
        block.clone(),
        vec![None],
        "period",
        policy,
        sources.to_vec(),
    )
    .unwrap()
}

#[test]
fn static_call_permission_requires_opt_in_and_every_original_declaration() {
    let (block, records) = sources(InlineAnnotation::Requested);
    let package = projected(&block, opt_in(), &records);
    assert!(package.permits_static_call_fusion());
    let reconstructed =
        AlgorithmCodePackage::construct(package.block().clone(), vec![None], "period")
            .unwrap()
            .with_emission_policy(opt_in());
    assert!(!reconstructed.permits_static_call_fusion());

    for policy in [
        EmissionPolicy::reviewable(),
        EmissionPolicy::balanced(),
        EmissionPolicy {
            inline: InlinePolicy::Annotated,
            ..opt_in()
        },
        EmissionPolicy {
            tile_contractions: true,
            ..opt_in()
        },
        EmissionPolicy {
            scalarize: ScalarizePolicy::All,
            ..opt_in()
        },
    ] {
        assert!(!projected(&block, policy, &records).permits_static_call_fusion());
        assert!(
            !package
                .clone()
                .with_emission_policy(policy)
                .with_emission_policy(opt_in())
                .permits_static_call_fusion()
        );
    }
    assert!(
        !package
            .with_product_choices(vec![ProductChoice::Portable])
            .with_product_choices(Vec::new())
            .permits_static_call_fusion()
    );
    let (vetoed, veto) = sources(InlineAnnotation::Never);
    assert!(!projected(&vetoed, opt_in(), &veto).permits_static_call_fusion());
}

#[test]
fn static_call_permission_declines_partial_or_mismatched_correlations() {
    let (block, records) = sources(InlineAnnotation::Unstated);
    assert!(projected(&block, opt_in(), &records).permits_static_call_fusion());
    let deny = |records: &[StaticCallSource]| {
        assert!(!projected(&block, opt_in(), records).permits_static_call_fusion());
    };
    deny(&records[..1]);
    let mut changed = records.clone();
    changed[1].specialization = records[0].specialization;
    deny(&changed);
    let mut changed = records.clone();
    changed[1].ordinal = 0;
    deny(&changed);
    let mut changed = records.clone();
    changed[1].name = records[0].name.clone();
    deny(&changed);
    let mut changed = records;
    changed[1].span = Span::DUMMY;
    deny(&changed);
}
