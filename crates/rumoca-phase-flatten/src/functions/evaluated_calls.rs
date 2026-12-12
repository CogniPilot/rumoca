//! MLS §8.3: a function-call equation `f(args);` has no residual, but its
//! function is evaluated, with any assertions in it. Equation flattening keeps
//! it as an assertion whose condition is the call itself
//! (`flat::AssertEquation`, `evaluated_call` set), so function collection and call
//! canonicalization treat the call like any other. Once the call carries its
//! collected function identity, this pass gives each function called this way
//! one generated Boolean function, `<f>__evaluated`, with `f`'s inputs, an
//! algorithm that calls `f`, and the output `true`; each such assertion then
//! calls it, so every later stage sees an ordinary assertion. The assertion
//! keeps its `evaluated_call` mark: ToDAE evaluates the call only where it can
//! replay `f`'s checks, and reports the call it cannot evaluate instead of
//! refusing the model.

use rumoca_ir_flat as flat;
use rustc_hash::FxHashMap;

use crate::errors::FlattenError;

pub(crate) fn lower_evaluated_calls(flat: &mut flat::Model) -> Result<(), FlattenError> {
    let pending = flat
        .assert_equations
        .iter()
        .chain(&flat.initial_assert_equations)
        .any(|assertion| assertion.evaluated_call);
    if !pending {
        return Ok(());
    }
    let mut next_instance = flat
        .functions
        .values()
        .filter_map(|function| function.instance_id)
        .map(|id| id.index())
        .max()
        .map_or(0, |max| max + 1);
    let boolean = flat.predefined_types.boolean;
    let mut wrappers: FxHashMap<rumoca_core::VarName, rumoca_core::Function> = FxHashMap::default();
    // Returns whether the assertion stays: a call to a function with nothing
    // to evaluate (an empty body and no output, which function collection
    // leaves out) is a no-op, so its assertion goes.
    let mut lower = |assertion: &mut flat::AssertEquation| -> Result<bool, FlattenError> {
        if !assertion.evaluated_call {
            return Ok(true);
        }
        // The call, alone or under its if-equation branch's guard.
        let Some(rumoca_core::Expression::FunctionCall {
            name, args, span, ..
        }) = assertion.evaluated_call_mut().map(|call| &*call)
        else {
            return Err(FlattenError::internal(
                "an evaluated function-call equation lost its call before lowering",
            ));
        };
        let (name, args, span) = (name.clone(), args.clone(), *span);
        // Call names are resolved before flatten, so a callee that function
        // collection did not keep is one with nothing to evaluate.
        let Some(callee) = flat.functions.get(name.var_name()) else {
            return Ok(false);
        };
        let wrapper = match wrappers.get(&callee.name) {
            Some(wrapper) => wrapper.clone(),
            None => {
                let wrapper =
                    evaluating_function(callee, &name, boolean, &flat.functions, next_instance)?;
                next_instance += 1;
                wrappers.insert(callee.name.clone(), wrapper.clone());
                wrapper
            }
        };
        let instance_id = wrapper.instance_id.ok_or_else(|| {
            FlattenError::internal("a generated evaluating function has no instance id")
        })?;
        let call = assertion
            .evaluated_call_mut()
            .expect("the call was found above");
        *call = rumoca_core::Expression::FunctionCall {
            // A generated reference: the call names the generated function,
            // not a source occurrence, so no replaceable-function selection
            // applies to it (that already happened for `f`).
            name: rumoca_core::Reference::generated(wrapper.name.as_str()).with_resolved_function(
                rumoca_core::ResolvedFunctionReference {
                    instance_id,
                    base_part_count: 0,
                    transitively_non_replaceable: wrapper.transitively_non_replaceable,
                },
            ),
            args,
            is_constructor: false,
            span,
        };
        Ok(true)
    };
    let mut failure = None;
    for assertions in [
        &mut flat.assert_equations,
        &mut flat.initial_assert_equations,
    ] {
        assertions.retain_mut(|assertion| match lower(assertion) {
            Ok(keep) => keep,
            Err(error) => {
                failure.get_or_insert(error);
                true
            }
        });
    }
    if let Some(error) = failure {
        return Err(error);
    }
    for (_, wrapper) in wrappers {
        flat.functions.insert(wrapper.name.clone(), wrapper);
    }
    Ok(())
}

/// `<callee>__evaluated`: the callee's inputs, an algorithm that calls the
/// callee with them, and a Boolean output that is `true` once the call returns.
fn evaluating_function(
    callee: &rumoca_core::Function,
    call: &rumoca_core::Reference,
    boolean: rumoca_core::TypeId,
    functions: &flat::VarNameIndexMap<rumoca_core::Function>,
    instance: u32,
) -> Result<rumoca_core::Function, FlattenError> {
    let span = callee.span;
    let base = format!("{}__evaluated", callee.name.as_str());
    let mut name = rumoca_core::VarName::new(&base);
    let mut suffix = 2;
    while functions.contains_key(&name) {
        name = rumoca_core::VarName::new(format!("{base}__{suffix}"));
        suffix += 1;
    }
    let scalar = rumoca_core::EffectiveType::new(boolean, boolean, [])
        .map_err(|error| FlattenError::internal(format!("Boolean result type: {error:?}")))?;
    let mut ok = rumoca_core::FunctionParam::new("ok", "Boolean", scalar, span);
    ok.default = Some(rumoca_core::Expression::Literal {
        value: rumoca_core::Literal::Boolean(true),
        span,
    });
    let args = callee
        .inputs
        .iter()
        .map(|input| rumoca_core::Expression::VarRef {
            name: rumoca_core::Reference::new(input.name.clone()),
            subscripts: Vec::new(),
            span,
        })
        .collect();
    let mut wrapper = rumoca_core::Function::new(name.as_str(), span);
    wrapper.instance_id = Some(rumoca_core::FunctionInstanceId::new(instance));
    wrapper.inputs = callee.inputs.clone();
    wrapper.outputs = vec![ok];
    wrapper.body = vec![rumoca_core::Statement::FunctionCall {
        comp: call.clone(),
        args,
        outputs: Vec::new(),
        span,
    }];
    wrapper.pure = callee.pure;
    wrapper.purity_declared = callee.purity_declared;
    wrapper.transitively_non_replaceable = callee.transitively_non_replaceable;
    Ok(wrapper)
}
