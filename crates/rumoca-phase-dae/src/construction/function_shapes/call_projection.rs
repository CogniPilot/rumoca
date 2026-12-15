//! Project fixed call operands and preserve whole runtime tensor operands.

use super::*;

struct CallInputProjection {
    prefix: ValueShape,
    element_inputs: Vec<FunctionValueShape>,
    vectorized_inputs: Vec<bool>,
}

pub(super) fn project_regular_call(
    reference: &rumoca_core::Reference,
    function: &rumoca_core::Function,
    actual_inputs: &[FunctionValueShape],
    input_values: &[Option<ProvenValue>],
    span: Span,
) -> Result<FunctionCallShapeCertificate, ToDaeError> {
    if function.inputs.len() != actual_inputs.len() {
        return Err(ToDaeError::unsupported_flat(
            "function vectorization proof",
            format!(
                "`{}` declares {} inputs but receives {}",
                reference.as_str(),
                function.inputs.len(),
                actual_inputs.len()
            ),
            span,
        ));
    }
    let CallInputProjection {
        prefix,
        element_inputs,
        vectorized_inputs,
    } = project_call_inputs(reference, function, actual_inputs, span)?;
    if !prefix.is_empty() {
        if actual_inputs.iter().any(|input| input.fixed().is_none()) {
            return Err(ToDaeError::unsupported_flat(
                "function vectorization proof",
                "a vectorized call cannot receive a runtime tensor",
                span,
            ));
        }
        require_exact_vectorization_owner(reference, function, span)?;
    }
    Ok(FunctionCallShapeCertificate {
        specialization: FunctionSpecializationKey {
            function: reference.var_name().clone(),
            inputs: element_inputs,
            input_values: input_values
                .iter()
                .zip(&vectorized_inputs)
                .map(|(value, vectorized)| (!*vectorized).then_some(*value).flatten())
                .collect(),
        },
        prefix,
        vectorized_inputs,
    })
}

fn project_call_inputs(
    reference: &rumoca_core::Reference,
    function: &rumoca_core::Function,
    actual_inputs: &[FunctionValueShape],
    span: Span,
) -> Result<CallInputProjection, ToDaeError> {
    let mut common_prefix: Option<ValueShape> = None;
    let mut element_inputs = Vec::with_capacity(actual_inputs.len());
    let mut vectorized_inputs = Vec::with_capacity(actual_inputs.len());
    for (parameter, actual) in function.inputs.iter().zip(actual_inputs) {
        let FunctionValueShape::Fixed(actual) = actual else {
            element_inputs.push(actual.clone());
            vectorized_inputs.push(false);
            continue;
        };
        let formal_rank = parameter.dimensions().len();
        // An under-ranked actual is an ordinary ill-typed call, not evidence
        // of vectorization. Preserve it intact so the declared-shape owner
        // reports the established exact rank mismatch.
        let (prefix, element) = if actual.len() > formal_rank {
            actual.split_at(actual.len() - formal_rank)
        } else {
            (&[][..], actual.as_slice())
        };
        let vectorized = !prefix.is_empty();
        if vectorized {
            unify_call_prefix(reference, &mut common_prefix, prefix, span)?;
        }
        vectorized_inputs.push(vectorized);
        element_inputs.push(FunctionValueShape::Fixed(element.to_vec()));
    }
    Ok(CallInputProjection {
        prefix: common_prefix.unwrap_or_default(),
        element_inputs,
        vectorized_inputs,
    })
}

fn unify_call_prefix(
    reference: &rumoca_core::Reference,
    common: &mut Option<ValueShape>,
    candidate: &[u32],
    span: Span,
) -> Result<(), ToDaeError> {
    match common {
        Some(expected) if expected.as_slice() != candidate => Err(ToDaeError::unsupported_flat(
            "function vectorization proof",
            format!(
                "`{}` has inconsistent automatic-vectorization prefixes: \
                     {expected:?} and {candidate:?}",
                reference.as_str()
            ),
            span,
        )),
        Some(_) => Ok(()),
        None => {
            *common = Some(candidate.to_vec());
            Ok(())
        }
    }
}

/// MLS §12.4.6 only admits automatic vectorization after callable selection
/// has proved a transitively non-replaceable owner.  Flat expresses that proof
/// as one exact collected function instance: replaceable exposure lookup is
/// completed before call canonicalization, and the occurrence is then tied to
/// the selected executable instance.  A name/declaration-only occurrence is
/// therefore not sufficient to mint a vectorization certificate.
fn require_exact_vectorization_owner(
    reference: &rumoca_core::Reference,
    function: &rumoca_core::Function,
    span: Span,
) -> Result<(), ToDaeError> {
    if !function.transitively_non_replaceable {
        return Err(ToDaeError::unsupported_flat(
            "function vectorization proof",
            format!(
                "`{}` is replaceable or lacks the constructor-proven transitive \
                 non-replaceability certificate (MLS §12.4.6/FUNC-026)",
                function.name
            ),
            span,
        ));
    }
    let expected = function.instance_id.ok_or_else(|| {
        ToDaeError::unsupported_flat(
            "function vectorization proof",
            format!(
                "`{}` has no exact selected function instance (MLS §12.4.6/FUNC-026)",
                function.name
            ),
            span,
        )
    })?;
    let resolved = reference.resolved_function().ok_or_else(|| {
        ToDaeError::unsupported_flat(
            "function vectorization proof",
            format!(
                "`{}` is replaceable or lacks a transitively non-replaceable exact owner \
                 (MLS §12.4.6/FUNC-026)",
                reference.as_str()
            ),
            span,
        )
    })?;
    if !resolved.transitively_non_replaceable {
        return Err(ToDaeError::unsupported_flat(
            "function vectorization proof",
            format!(
                "`{}` lacks an occurrence-proven transitively non-replaceable exposure path \
                 (MLS §12.4.6/FUNC-026)",
                reference.as_str()
            ),
            span,
        ));
    }
    if resolved.instance_id != expected {
        return Err(ToDaeError::unsupported_flat(
            "function vectorization proof",
            format!(
                "`{}` selects function instance {}, but `{}` is instance {} \
                 (MLS §12.4.6/FUNC-026)",
                reference.as_str(),
                resolved.instance_id.index(),
                function.name,
                expected.index()
            ),
            span,
        ));
    }
    Ok(())
}
