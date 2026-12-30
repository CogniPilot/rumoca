use super::*;
use rumoca_core::ExtentConstraint;
use serde_json::json;

fn writer(data: ValueType, result: ValueType, folded: bool) -> Dae {
    let source = TestSource::new(EXTERNAL_SOURCE);
    let at = source.source(EXTERNAL_SOURCE, 0);
    Dae::construct(source.map, |dae| {
        let (text, matrix, flag, output) = dae.types(|types| {
            Ok((
                types.derived(ValueType::scalar(ScalarType::String), at)?,
                types.derived(data, at)?,
                types.derived(ValueType::scalar(ScalarType::Boolean), at)?,
                types.derived(result, at)?,
            ))
        })?;
        let inputs = [text, text, matrix, flag, text];
        let signature = FunctionSignature::new(VarName::new("save"), inputs, [output], at);
        dae.function(signature, |dae, reservation| {
            let (params, success) = dae.functions(|functions| {
                let params = ["path", "key", "values", "more", "version"]
                    .into_iter()
                    .enumerate()
                    .map(|(i, name)| functions.parameter(&reservation, VarName::new(name), i, at))
                    .collect::<Result<Vec<_>, _>>()?;
                let success = functions.output(&reservation, VarName::new("done"), 0, at)?;
                Ok((params, success))
            })?;
            let args = writer_arguments(dae, &params, folded, at)?;
            let body = ExternalFunctionBody::new(
                FunctionPurity::Impure,
                ExternalLanguage::C,
                VarName::new("ModelicaIO_writeRealMatrix"),
                args.into_iter().map(ExternalArgument::Input),
                Some(success),
                ExternalLinkage::default(),
            );
            dae.functions(|functions| functions.define_external(reservation, body, at))
        })
        .map(|_| ())
    })
    .unwrap()
}

fn writer_arguments<'dae>(
    dae: &mut DaeConstruction<'dae>,
    params: &[FunctionParameterId<'dae>],
    folded: bool,
    at: DaeProvenance,
) -> Result<Vec<ExprId<'dae>>, DaeConstructionError> {
    dae.expressions(|expr| {
        let mut args = params
            .iter()
            .map(|p| expr.at(at).function_parameter(*p))
            .collect::<Result<Vec<_>, _>>()?;
        for (index, axis) in [1, 2].into_iter().enumerate() {
            let extent = if folded {
                expr.at(at).literal(DaeLiteral::Integer(axis + 1))?
            } else {
                // Each use reads the same formal through a new expression.
                let array = expr.at(at).function_parameter(params[2])?;
                let dim = expr.at(at).literal(DaeLiteral::Integer(axis))?;
                expr.at(at).builtin(PureBuiltin::Size, [array, dim])?
            };
            args.insert(3 + index, extent);
        }
        Ok(args)
    })
}

fn fixed() -> ValueType {
    ValueType::array(ScalarType::Real, [2, 3])
}

fn descriptor() -> ValueType {
    ValueType::runtime_tensor(ScalarType::Real, [ExtentConstraint::Flexible; 2]).unwrap()
}

#[test]
fn checked_writer_survives_replay_with_literal_or_parameter_sizes() {
    for (data, folded) in [(fixed(), true), (fixed(), false), (descriptor(), false)] {
        let dae = writer(data, ValueType::scalar(ScalarType::Boolean), folded);
        let expected = Some(MatInterface::WriteRealMatrix);
        assert_eq!(mat_interface(&dae), expected);
        let bytes = bincode::serialize(&dae).unwrap();
        let replayed: Dae = bincode::deserialize(&bytes).unwrap();
        assert_eq!(mat_interface(&replayed), expected);
        assert_eq!(bincode::serialize(&replayed).unwrap(), bytes);
    }
}

#[test]
fn writer_needs_a_real_matrix_exact_extents_and_a_boolean_result() {
    let flag = ValueType::scalar(ScalarType::Boolean);
    for data in [
        ValueType::array(ScalarType::Real, [3, 2]),
        ValueType::array(ScalarType::Real, [2]),
        ValueType::array(ScalarType::Integer, [2, 3]),
        descriptor(),
    ] {
        assert_eq!(mat_interface(&writer(data, flag.clone(), true)), None);
    }
    for result in [
        ValueType::scalar(ScalarType::Integer),
        ValueType::array(ScalarType::Boolean, [1]),
    ] {
        assert_eq!(mat_interface(&writer(fixed(), result, true)), None);
    }
}

#[test]
fn replay_derives_writer_identity_from_the_ordered_interface() {
    for (data, folded) in [(fixed(), true), (descriptor(), false)] {
        let dae = writer(data, ValueType::scalar(ScalarType::Boolean), folded);
        let wire = serde_json::to_value(&dae).unwrap();
        let mut forged = wire.clone();
        forged["storage"]["functions"][0]["external"]["mat_interface"] = json!("write_real_matrix");
        assert!(serde_json::from_value::<Dae>(forged).is_err());
        for change in 0..8 {
            let mut edited = wire.clone();
            let body = &mut edited["storage"]["functions"][0]["external"];
            let args = body["arguments"].as_array_mut().unwrap();
            match change {
                0 => args.swap(0, 1),
                1 => args.swap(3, 4),
                2 => args[4] = args[3].clone(),
                3 => args.swap(5, 6),
                4 => body["purity"] = json!("pure"),
                5 => body["language"] = json!("builtin"),
                6 => body["symbol"] = json!("other_writer"),
                _ => {
                    args.push(json!({"output":0}));
                    body["result"] = json!(null);
                }
            }
            let replayed: Dae = serde_json::from_value(edited).unwrap();
            let purity = if change == 4 {
                FunctionPurity::Pure
            } else {
                FunctionPurity::Impure
            };
            assert_eq!(
                mat_interface_with_purity(&replayed, purity),
                None,
                "mutation {change}"
            );
        }
    }
}
