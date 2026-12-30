use super::*;
use ScalarType::{Boolean, Integer, Real, String as Text};
use serde_json::json;

fn declared(symbol: &str, inputs: &[ValueType], results: &[ValueType]) -> Dae {
    let source = TestSource::new(EXTERNAL_SOURCE);
    let at = source.source(EXTERNAL_SOURCE, 0);
    Dae::construct(source.map, |dae| {
        let ids = dae.types(|types| {
            inputs
                .iter()
                .chain(results)
                .cloned()
                .map(|ty| types.derived(ty, at))
                .collect::<Result<Vec<_>, _>>()
        })?;
        let (parameters, outputs) = ids.split_at(inputs.len());
        let signature = FunctionSignature::new(
            VarName::new("scan"),
            parameters.iter().copied(),
            outputs.iter().copied(),
            at,
        );
        dae.function(signature, |dae, reservation| {
            let (parameters, outputs) = dae.functions(|functions| {
                let param = |i| VarName::new(format!("p{i}"));
                let params = (0..inputs.len())
                    .map(|i| functions.parameter(&reservation, param(i), i, at))
                    .collect::<Result<Vec<_>, _>>()?;
                let outputs = (0..results.len())
                    .map(|i| functions.output(&reservation, VarName::new(format!("y{i}")), i, at))
                    .collect::<Result<Vec<_>, _>>()?;
                Ok((params, outputs))
            })?;
            let mut args = dae.expressions(|expr| {
                parameters
                    .into_iter()
                    .map(|p| expr.at(at).function_parameter(p))
                    .map(|result| result.map(ExternalArgument::Input))
                    .collect::<Result<Vec<_>, _>>()
            })?;
            let result = if let [only] = outputs.as_slice() {
                Some(*only)
            } else {
                args.extend(outputs.into_iter().map(ExternalArgument::Output));
                None
            };
            let body = ExternalFunctionBody::new(
                FunctionPurity::Pure,
                ExternalLanguage::C,
                VarName::new(symbol),
                args,
                result,
                ExternalLinkage::default(),
            );
            dae.functions(|functions| functions.define_external(reservation, body, at))
        })
        .map(|_| ())
    })
    .unwrap()
}

fn scanner(dae: &Dae) -> Option<IoInterface> {
    io_interface_with_purity(dae, FunctionPurity::Pure)
}

#[test]
fn scanner_declarations_survive_wire_replay_without_granting_a_native_body() {
    let words = [Text, Integer].map(ValueType::scalar);
    let numbers = [Text, Integer, Boolean].map(ValueType::scalar);
    for (suffix, inputs, value, expected) in [
        (
            "skipWhiteSpace",
            &words[..],
            None,
            IoInterface::SkipWhiteSpace,
        ),
        (
            "scanInteger",
            &numbers[..],
            Some(Integer),
            IoInterface::ScanInteger,
        ),
        ("scanReal", &numbers[..], Some(Real), IoInterface::ScanReal),
        (
            "scanString",
            &words[..],
            Some(Text),
            IoInterface::ScanString,
        ),
        (
            "scanIdentifier",
            &words[..],
            Some(Text),
            IoInterface::ScanIdentifier,
        ),
    ] {
        let outputs = std::iter::once(Integer)
            .chain(value)
            .map(ValueType::scalar)
            .collect::<Vec<_>>();
        let dae = declared(&format!("ModelicaStrings_{suffix}"), inputs, &outputs);
        assert_eq!(scanner(&dae), Some(expected));
        let wire = serde_json::to_value(&dae).unwrap();
        let replayed: Dae = serde_json::from_value(wire.clone()).unwrap();
        assert_eq!(scanner(&replayed), Some(expected));
        assert_eq!(serde_json::to_value(replayed).unwrap(), wire);
    }
}

#[test]
fn scanner_refuses_wrong_arity_or_type_even_when_the_symbol_matches() {
    let words = [Text, Integer].map(ValueType::scalar);
    let numbers = [Text, Integer, Boolean].map(ValueType::scalar);
    let integers = [Integer; 2].map(ValueType::scalar);
    let symbol = "ModelicaStrings_scanInteger";
    assert_eq!(scanner(&declared(symbol, &words, &integers)), None);
    assert_eq!(
        scanner(&declared(symbol, &numbers, &[ValueType::scalar(Integer)])),
        None
    );
    for bad in [ValueType::scalar(Real), ValueType::array(Integer, [1])] {
        let outputs = [ValueType::scalar(Integer), bad];
        assert_eq!(scanner(&declared(symbol, &numbers, &outputs)), None);
    }
    let output = [Integer, Text].map(ValueType::scalar);
    assert_eq!(
        scanner(&declared("ModelicaStrings_scanString", &numbers, &output)),
        None
    );
}

#[test]
fn replay_rechecks_the_scanner_return_form_and_ordered_arguments() {
    let inputs = [Text, Integer, Boolean].map(ValueType::scalar);
    let outputs = [Integer; 2].map(ValueType::scalar);
    let dae = declared("ModelicaStrings_scanInteger", &inputs, &outputs);
    let wire = serde_json::to_value(&dae).unwrap();
    let mut forged = wire.clone();
    forged["storage"]["functions"][0]["external"]["io_interface"] = json!("scan_integer");
    assert!(serde_json::from_value::<Dae>(forged).is_err());
    for mutation in 0..6 {
        let mut edited = wire.clone();
        let body = &mut edited["storage"]["functions"][0]["external"];
        let args = body["arguments"].as_array_mut().unwrap();
        match mutation {
            0 => args.swap(3, 4),
            1 => args.swap(1, 2),
            2 => body["language"] = json!("builtin"),
            3 => body["purity"] = json!("impure"),
            4 => body["symbol"] = json!("Other_scanInteger"),
            _ => {
                let next = args.remove(3);
                body["result"] = next["output"].clone();
            }
        }
        let replayed: Dae = serde_json::from_value(edited).unwrap();
        let purity = if mutation == 3 {
            FunctionPurity::Impure
        } else {
            FunctionPurity::Pure
        };
        assert_eq!(
            io_interface_with_purity(&replayed, purity),
            None,
            "mutation {mutation}"
        );
    }
}
