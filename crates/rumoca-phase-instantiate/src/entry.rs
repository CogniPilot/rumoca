use super::*;

/// Instantiate a [`ResolvedTree`], finding and instantiating the named model.
pub fn instantiate(
    resolved: ResolvedTree,
    model_name: &str,
) -> InstantiateResult<ast::InstancedTree> {
    instantiate_with_options(resolved, model_name, InstantiateOptions::default())
}

/// Instantiate a resolved tree with caller-supplied instantiation options.
pub fn instantiate_with_options(
    resolved: ResolvedTree,
    model_name: &str,
    options: InstantiateOptions,
) -> InstantiateResult<ast::InstancedTree> {
    let tree = resolved.into_inner();
    let overlay = instantiate_model_with_options(&tree, model_name, options)?;
    Ok(ast::InstancedTree::new(tree, overlay))
}

pub(crate) fn description_tokens_to_string(tokens: &[rumoca_core::Token]) -> Option<String> {
    if tokens.is_empty() {
        return None;
    }
    Some(tokens.iter().map(|token| token.text.as_ref()).collect())
}

/// Begin the overlay of root class `model`: the root facts every instantiation
/// of it records, whether or not inner declarations are synthesized later.
/// MLS §4.7: a partial root may legally contain partial components.
pub(crate) fn begin_root_overlay(
    tree: &ast::ClassTree,
    ctx: &mut InstantiateContext,
    model: &ast::ClassDef,
) -> ast::InstanceOverlay {
    let mut overlay = ast::InstanceOverlay::new();
    ctx.set_allow_partial_instantiation(model.partial);
    overlay.is_partial = model.partial;
    overlay.root_class_span = root_class_span(tree, model);
    overlay.class_type = model.class_type.clone();
    overlay.root_description = description_tokens_to_string(&model.description);
    overlay
}

/// The span of the root class's name token, through the one Location-to-Span
/// path. The span only labels the root's facts, so it is optional: a name
/// without a source location, or one whose file the tree does not register,
/// has no span, and instantiation never fails for want of one.
fn root_class_span(tree: &ast::ClassTree, model: &ast::ClassDef) -> Option<rumoca_core::Span> {
    location_to_span(&model.name.location, &tree.source_map, "root class name").ok()
}

/// Instantiate a model and return structured outcome.
///
/// This function distinguishes between:
/// - `Success`: Model instantiated successfully
/// - `NeedsInner`: Model has outer components without matching inner declarations
/// - `Error`: Actual instantiation error
///
/// MLS §5.4: Models with `outer` components need `inner` declarations from
/// an enclosing scope. These are not failures - they're context-dependent models.
pub fn instantiate_model_with_outcome(
    tree: &ast::ClassTree,
    model_name: &str,
) -> InstantiationOutcome {
    instantiate_model_with_outcome_options(tree, model_name, InstantiateOptions::default())
}

/// Instantiate a model and return structured outcome with caller-supplied options.
pub fn instantiate_model_with_outcome_options(
    tree: &ast::ClassTree,
    model_name: &str,
    options: InstantiateOptions,
) -> InstantiationOutcome {
    crate::inheritance::with_eval_components(tree, || {
        instantiate_model_in_tree(tree, model_name, options)
    })
}

/// Instantiate `model_name` of `tree`; the caller keeps the effective
/// components evaluation resolves along the way.
fn instantiate_model_in_tree(
    tree: &ast::ClassTree,
    model_name: &str,
    options: InstantiateOptions,
) -> InstantiationOutcome {
    // `options` is still needed below for the missing-inner retry, so clone it
    // into the context (the inner Vec is empty on the common path).
    let mut ctx = InstantiateContext::with_options(options.clone());
    ctx.index_source_scopes(tree);
    if let Err(error) = ctx.issue_record_constructors(tree) {
        return InstantiationOutcome::Error(error);
    }

    // Seed the root modification environment with any synthetic structural
    // overrides. These flow down to nested components exactly like source-level
    // modifications, so array dimensions and conditional components re-evaluate.
    for (target, value) in options.root_modifications.iter().cloned() {
        ctx.mod_env_mut().add(target, value);
    }

    // Find the model to instantiate using qualified name lookup
    let model = match find_class_in_tree(tree, model_name) {
        Some(m) => m,
        None => {
            return InstantiationOutcome::Error(Box::new(InstantiateError::ModelNotFound(
                model_name.to_string(),
            )));
        }
    };

    let mut overlay = begin_root_overlay(tree, &mut ctx, model);

    // Instantiate the root model
    if let Err(e) = instantiate_class(tree, model, None, None, &mut ctx, &mut overlay) {
        return InstantiationOutcome::Error(e);
    }

    // Check if there are missing inner declarations
    if ctx.has_missing_inners() {
        // MLS §5.4: Attempt to synthesize default inner declarations and retry.
        let missing = ctx.missing_inner_infos().to_vec();
        match retry_with_synthetic_inners(tree, model, &missing, options) {
            Ok(mut retry_overlay) => {
                retry_overlay.synthesized_inners = missing
                    .iter()
                    .map(|info| info.name.clone())
                    .collect::<std::collections::BTreeSet<_>>()
                    .into_iter()
                    .collect();
                successful_instantiation_outcome(
                    tree,
                    retry_overlay,
                    ctx.record_constructors.clone(),
                )
            }
            Err(SyntheticInnerError::StillMissing { names }) => {
                let span_by_name: std::collections::HashMap<_, _> = missing
                    .iter()
                    .map(|info| (info.name.as_str(), info.span))
                    .collect();
                let missing_spans = names
                    .iter()
                    .filter_map(|name| span_by_name.get(name.as_str()).copied())
                    .collect();
                InstantiationOutcome::NeedsInner {
                    missing_inners: names,
                    missing_spans,
                    partial_overlay: overlay,
                }
            }
            Err(SyntheticInnerError::InstantiationFailed) => {
                // Retry failed; fall back to original NeedsInner result.
                InstantiationOutcome::NeedsInner {
                    missing_inners: ctx.missing_inner_names(),
                    missing_spans: ctx.missing_inner_spans(),
                    partial_overlay: overlay,
                }
            }
            Err(SyntheticInnerError::SourceContext(error)) => InstantiationOutcome::Error(error),
            Err(SyntheticInnerError::Rejected(error)) => InstantiationOutcome::Error(error),
        }
    } else {
        successful_instantiation_outcome(tree, overlay, ctx.record_constructors.clone())
    }
}

fn successful_instantiation_outcome(
    tree: &ast::ClassTree,
    mut overlay: ast::InstanceOverlay,
    record_constructors: ast::RecordConstructorTable,
) -> InstantiationOutcome {
    match resolve_post_materialization_component_targets(tree, &mut overlay) {
        Ok(()) => {
            overlay.record_constructors = record_constructors;
            InstantiationOutcome::Success(overlay)
        }
        Err(error) => InstantiationOutcome::Error(error),
    }
}

impl InstantiateContext {
    /// Issue the record constructor table for `tree` before anything is
    /// instantiated, so every record constructor call binds by it.
    pub(crate) fn issue_record_constructors(
        &mut self,
        tree: &ast::ClassTree,
    ) -> InstantiateResult<()> {
        self.record_constructors = record_constructor_table(tree)?;
        Ok(())
    }
}

/// MLS 3.7 §12.6: the constructor inputs of every record class the tree
/// holds (each nested class visited, keyed by its declaration), in order, from
/// its effective components (inherited ones first, the record's own
/// overriding in place, extends modifications applied): the one table every
/// later phase binds a constructor call by. A component that does not allow a
/// modification (`final`) is marked: it is no input of the constructor.
pub(crate) fn record_constructor_table(
    tree: &ast::ClassTree,
) -> InstantiateResult<ast::RecordConstructorTable> {
    let mut cache = crate::inheritance::InheritanceCache::default();
    let mut table = ast::RecordConstructorTable::default();
    let mut pending: Vec<&ast::ClassDef> = tree.definitions.classes.values().collect();
    while let Some(class) = pending.pop() {
        pending.extend(class.classes.values());
        let (rumoca_core::ClassType::Record, Some(def_id)) = (&class.class_type, class.def_id)
        else {
            continue;
        };
        let record = class;
        // A record that declares its own constructors has no automatic one
        // (MLS 3.7 §14.3), so no signature is issued for it.
        if ast::declared_record_constructors(record, |id| tree.get_class_by_def_id(id)).is_some() {
            continue;
        }
        let effective =
            crate::inheritance::get_effective_components_with_cache(tree, record, &mut cache)?;
        let components = if effective.is_empty() {
            &record.components
        } else {
            &effective
        };
        let inputs = components
            .iter()
            .map(|(name, component)| ast::RecordConstructorInput {
                name: name.clone(),
                final_: component.is_final,
                has_default: component.binding.is_some(),
            })
            .collect();
        table.insert(def_id, inputs);
    }
    Ok(table)
}

/// Instantiate a model, returning an error if instantiation fails.
///
/// Convenience wrapper that treats missing inner declarations as errors.
/// For more nuanced handling, use [`instantiate_model_with_outcome`].
///
/// # Arguments
///
/// * `tree` - Reference to the class tree
/// * `model_name` - Name of the model to instantiate as root
///
/// # Returns
///
/// An `ast::InstanceOverlay` with the instantiation results, or an error.
pub fn instantiate_model(
    tree: &ast::ClassTree,
    model_name: &str,
) -> InstantiateResult<ast::InstanceOverlay> {
    instantiate_model_with_options(tree, model_name, InstantiateOptions::default())
}

/// Instantiate a model with caller-supplied instantiation options.
pub fn instantiate_model_with_options(
    tree: &ast::ClassTree,
    model_name: &str,
    options: InstantiateOptions,
) -> InstantiateResult<ast::InstanceOverlay> {
    instantiate_model_with_outcome_options(tree, model_name, options).into_result()
}
