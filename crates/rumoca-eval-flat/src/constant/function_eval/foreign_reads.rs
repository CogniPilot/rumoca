//! Translation-only external calls with verified result destinations (FLAT-C06).

use rumoca_core::foreign_read::{ReadArgument, ReadElement};
use rumoca_core::{EnumerationDeclaration, Expression, Function, FunctionParam, Subscript};

use super::{EvalError, EvalState, FunctionEnv, Value, eval_expr_in_function};
use crate::constant::{DeclaredScalar, EvalEnvironment, TranslationInventory};
use crate::translation_reads::TranslationRead;

/// One external call in ABI order. Its destinations cover each declared output
/// exactly once, including any return-form result at the end.
pub(super) struct CheckedRead<'a> {
    row: TranslationRead,
    inventory: &'a TranslationInventory,
    inputs: Vec<(&'a Expression, ReadElement)>,
    outputs: Vec<Destination<'a>>,
}

struct Destination<'a> {
    formal: &'a FunctionParam,
    enumeration: Option<&'a EnumerationDeclaration>,
}

pub(super) fn translation_read<'a>(
    func: &'a Function,
    ctx: &'a dyn EvalEnvironment,
) -> Option<CheckedRead<'a>> {
    let external = func.external.as_ref()?;
    let row = TranslationRead::from_external(
        &external.language,
        external
            .function_name
            .as_deref()
            .unwrap_or(func.name.last_segment()),
    )?;
    if external.args.len() != row.interface().len()
        || external.output_name.is_some() != row.returns().is_some()
        || (row == TranslationRead::Utf8Octets && !octet_signature(func, ctx))
    {
        return None;
    }
    let inventory = ctx.translation()?;
    if inventory.files.is_none() && !func.body_is_pure() {
        return None;
    }
    let mut call = CheckedRead {
        row,
        inventory,
        inputs: Vec::new(),
        outputs: Vec::new(),
    };
    for (argument, &role) in external.args.iter().zip(row.interface()) {
        match role {
            ReadArgument::Input(element) => call.inputs.push((argument, element)),
            ReadArgument::Output(element, rank) => {
                let Expression::VarRef {
                    name, subscripts, ..
                } = argument
                else {
                    return None;
                };
                if !subscripts.is_empty() {
                    return None;
                }
                let output = destination(func, ctx, name.as_str(), element, rank)?;
                if let (Some(reference), Some(formal)) =
                    (name.component_ref(), output.formal.def_id)
                    && reference.target_def_id() != formal
                {
                    return None;
                }
                call.push(output)?;
            }
        }
    }
    if let (Some(output), Some(element)) = (&external.output_name, row.returns()) {
        call.push(destination(func, ctx, output, element, 0)?)?;
    }
    if matches!(
        row,
        TranslationRead::ScanInteger | TranslationRead::SkipWhiteSpace | TranslationRead::ReadLine
    ) && !call.text_signature(func, ctx)
    {
        return None;
    }
    (call.outputs.len() == func.outputs.len()).then_some(call)
}

fn octet_signature(func: &Function, ctx: &dyn EvalEnvironment) -> bool {
    let ([input], [output]) = (func.inputs.as_slice(), func.outputs.as_slice()) else {
        return false;
    };
    func.body_is_pure()
        && input.dimensions().is_empty()
        && ctx
            .predefined_types()
            .is_some_and(|types| input.effective_type.canonical_type() == types.string)
        && matches!(output.shape_expr.as_slice(), [Subscript::Colon { .. }])
}

fn scalar_element(scalar: DeclaredScalar) -> ReadElement {
    match scalar {
        DeclaredScalar::Integer => ReadElement::Integer,
        DeclaredScalar::Boolean => ReadElement::Boolean,
        DeclaredScalar::Real => ReadElement::Real,
        DeclaredScalar::String => ReadElement::String,
    }
}

fn direct_scalar(
    actual: &Expression,
    formal: &FunctionParam,
    kind: ReadElement,
    types: &rumoca_ir_flat::PredefinedTypeIds,
) -> bool {
    let Expression::VarRef {
        name, subscripts, ..
    } = actual
    else {
        return false;
    };
    let Some(reference) = name.component_ref() else {
        return false;
    };
    matches!(reference.parts(), [part] if part.subs.is_empty() && Some(part.def_id) == formal.def_id)
        && subscripts.is_empty()
        && formal.dimensions().is_empty()
        && DeclaredScalar::of(&formal.effective_type, types).map(scalar_element) == Some(kind)
}

fn destination<'a>(
    func: &'a Function,
    ctx: &'a dyn EvalEnvironment,
    name: &str,
    element: ReadElement,
    rank: usize,
) -> Option<Destination<'a>> {
    let formal = func.outputs.iter().find(|output| output.name == name)?;
    if formal.dimensions().len() != rank {
        return None;
    }
    let declared = DeclaredScalar::of(&formal.effective_type, &ctx.predefined_types()?);
    let enumeration = match (element, declared) {
        (_, Some(scalar)) if element == scalar_element(scalar) => None,
        (ReadElement::Enumeration(literals), None) => {
            let declaration = ctx
                .translation()?
                .enumerations()
                .get(&formal.type_def_id?)?;
            if declaration.literals.as_slice() != literals {
                return None;
            }
            Some(declaration)
        }
        _ => return None,
    };
    Some(Destination {
        formal,
        enumeration,
    })
}

impl<'a> CheckedRead<'a> {
    /// Match direct scalar inputs and outputs in declaration order. Only
    /// the line reader has both a C return and an output argument.
    fn text_signature(&self, func: &Function, ctx: &dyn EvalEnvironment) -> bool {
        let Some(types) = ctx.predefined_types() else {
            return false;
        };
        let declared = match self.row {
            TranslationRead::ReadLine => func.purity_declared && !func.pure,
            _ => func.body_is_pure(),
        };
        let argument_count = self
            .outputs
            .len()
            .saturating_sub(usize::from(self.row.returns().is_some()));
        let (arguments, result) = self.outputs.split_at(argument_count);
        declared
            && self.outputs.len() == func.outputs.len()
            && self.inputs.len() == func.inputs.len()
            && self
                .inputs
                .iter()
                .zip(&func.inputs)
                .all(|((actual, kind), formal)| direct_scalar(actual, formal, *kind, &types))
            && result
                .iter()
                .chain(arguments)
                .zip(&func.outputs)
                .all(|(dest, formal)| {
                    dest.formal.def_id.is_some() && dest.formal.def_id == formal.def_id
                })
    }

    fn push(&mut self, output: Destination<'a>) -> Option<()> {
        if self
            .outputs
            .iter()
            .any(|other| other.formal.name == output.formal.name)
        {
            return None;
        }
        self.outputs.push(output);
        Some(())
    }

    pub(super) fn execute(
        self,
        env: &mut FunctionEnv,
        eval: &EvalState<'_>,
    ) -> Result<(), EvalError> {
        let mismatch = || {
            EvalError::function_error(
                format!(
                    "external interface outside the `{}` catalog row",
                    self.row.entry_point()
                ),
                eval.span,
            )
        };
        let mut inputs = Vec::with_capacity(self.inputs.len());
        for (argument, element) in self.inputs {
            let value = eval_expr_in_function(argument, env, eval)?;
            if !has_element(&value, element) {
                return Err(mismatch());
            }
            inputs.push(value);
        }
        for output in &self.outputs {
            if !self
                .row
                .accepts_output_extents(&inputs, &env.declared_dimensions(output.formal, eval)?)
            {
                return Err(mismatch());
            }
        }
        let values = self
            .row
            .evaluate_with_files(
                &inputs,
                self.inventory
                    .files
                    .as_ref()
                    .map(|files| (&files.resources, &files.text)),
            )
            .map_err(|error| EvalError::function_error(error.to_string(), eval.span))?;
        if values.len() != self.outputs.len() {
            return Err(mismatch());
        }
        for (output, value) in self.outputs.into_iter().zip(values) {
            let value = output.convert(value).ok_or_else(mismatch)?;
            *env.outputs
                .get_mut(&output.formal.name)
                .ok_or_else(mismatch)? = super::Slot::Value(value);
        }
        Ok(())
    }
}

impl Destination<'_> {
    fn convert(&self, value: Value) -> Option<Value> {
        let Some(declared) = self.enumeration else {
            return Some(value);
        };
        let Value::Integer(ordinal) = value else {
            return None;
        };
        let index = usize::try_from(ordinal).ok()?.checked_sub(1)?;
        Some(Value::Enum(
            declared.name.clone(),
            declared.literals.get(index)?.clone(),
        ))
    }
}

fn has_element(value: &Value, element: ReadElement) -> bool {
    matches!(
        (value, element),
        (Value::String(_), ReadElement::String)
            | (Value::Integer(_), ReadElement::Integer)
            | (Value::Real(_), ReadElement::Real)
            | (Value::Bool(_), ReadElement::Boolean)
    )
}
