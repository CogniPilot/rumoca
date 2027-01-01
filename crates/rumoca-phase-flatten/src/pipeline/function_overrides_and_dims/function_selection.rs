//! Callable selection: which function declaration a call occurrence
//! exposes and which implementation it selects.

use super::*;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct FunctionSelection {
    pub(super) exposure: rumoca_core::DefId,
    pub(super) implementation: rumoca_core::DefId,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum CallOccurrenceIdentity {
    SelectedImplementation,
    ExposedDeclaration,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct ResolvedFunctionRewrite {
    pub(super) display_name: String,
    pub(super) selection: FunctionSelection,
    /// The exact replaceable function slot whose modifier arguments the
    /// projection must use. Several slots can select one implementation.
    pub(super) modifier_slot: Option<rumoca_core::DefId>,
    pub(super) occurrence_identity: CallOccurrenceIdentity,
    pub(super) exposed_package: Option<(String, rumoca_core::DefId)>,
    /// Respell the occurrence as the selected implementation's own qualified
    /// class path instead of keeping the source alias spelling. Set by the
    /// replaceable-function redeclare projection, whose selected target has a
    /// different name than the alias slot the source call names.
    pub(super) spell_exact_target: bool,
}

/// True when the callable is a class kind that never selects a function
/// implementation, so exact function-selection identity is not defined for it.
///
/// * `record` — record constructor (MLS §12.6); the constructor is derived
///   from the record declaration itself.
/// * `type` — conversion to an enumeration or derived predefined type
///   (MLS §4.8.5.2); a `type` can never declare a function body.
///
/// Both keep their original reference and are lowered by their own typed
/// paths later in flatten.
fn callable_selects_no_function_implementation(class_def: &rumoca_ir_ast::ClassDef) -> bool {
    matches!(
        class_def.class_type,
        rumoca_core::ClassType::Record | rumoca_core::ClassType::Type
    )
}

fn resolve_exact_constructor_rewrite(
    reference: &rumoca_core::Reference,
    target: rumoca_core::DefId,
    ctx: &FunctionOverrideRewriteContext<'_>,
    span: rumoca_core::Span,
) -> Result<ResolvedFunctionRewrite, FlattenError> {
    let target_class = ctx.class_index.get(target).ok_or_else(|| {
        FlattenError::missing_function_selection_identity(
            reference.as_str(),
            "constructor target DefId is absent from the resolved class index",
            span,
        )
    })?;
    if target_class.class_type == rumoca_core::ClassType::Package {
        return Err(FlattenError::missing_function_selection_identity(
            reference.as_str(),
            "constructor target DefId resolves to a package",
            span,
        ));
    }
    resolved_function_rewrite(
        reference,
        FunctionSelection {
            exposure: target,
            implementation: target,
        },
        None,
        ctx,
        span,
        "selected constructor has no canonical display entry",
    )
}

fn exact_function_implementation(
    reference: &rumoca_core::Reference,
    exposure: rumoca_core::DefId,
    class_def: &rumoca_ir_ast::ClassDef,
    ctx: &FunctionOverrideRewriteContext<'_>,
    span: rumoca_core::Span,
) -> Result<rumoca_core::DefId, FlattenError> {
    if class_def.class_type != rumoca_core::ClassType::Function {
        return Err(FlattenError::missing_function_selection_identity(
            reference.as_str(),
            "call target DefId does not resolve to a function",
            span,
        ));
    }
    let implementation = if function_alias_requires_exact_selection(ctx.class_index, class_def) {
        resolve_function_extends_target_def_id(ctx.class_index, exposure).ok_or_else(|| {
            FlattenError::missing_function_selection_identity(
                reference.as_str(),
                "exposed function has no unique exact extends implementation",
                span,
            )
        })?
    } else {
        exposure
    };
    Ok(implementation)
}

fn exact_external_object_constructor_selection(
    reference: &rumoca_core::Reference,
    owner: rumoca_core::DefId,
    ctx: &FunctionOverrideRewriteContext<'_>,
    span: rumoca_core::Span,
) -> Result<Option<FunctionSelection>, FlattenError> {
    let lifecycle = ctx
        .class_index
        .external_object_lifecycle(owner)
        .map_err(|error| {
            FlattenError::missing_function_selection_identity(
                reference.as_str(),
                error.required_fact(),
                span,
            )
        })?;
    Ok(lifecycle.map(|lifecycle| FunctionSelection {
        exposure: lifecycle.owner_def_id(),
        implementation: lifecycle.constructor_def_id(),
    }))
}

fn exact_function_exposure(
    reference: &rumoca_core::Reference,
    component_ref: &rumoca_core::ComponentReference,
    current_target: rumoca_core::DefId,
    implementation: rumoca_core::DefId,
    ctx: &FunctionOverrideRewriteContext<'_>,
    span: rumoca_core::Span,
) -> Result<rumoca_core::DefId, FlattenError> {
    let mut exposures = FxHashSet::default();
    if let Some(prefix) = component_ref.component_scope().prefix_parts().last() {
        let owner = exact_prefix_owner_def_id(ctx.class_index, prefix.def_id).ok_or_else(|| {
            FlattenError::missing_function_selection_identity(
                reference.as_str(),
                "callable prefix DefId has no exact class owner",
                span,
            )
        })?;
        collect_function_exposures_for_implementation(
            ctx.class_index,
            owner,
            implementation,
            &mut FxHashSet::default(),
            &mut exposures,
        );
        if exposures.is_empty() {
            // MLS 7.3: the prefix names a replaceable package alias whose
            // redeclaration provides the selected implementation.
            for package in ctx
                .override_packages
                .iter()
                .filter(|package| package.alias == prefix.ident.as_str())
            {
                collect_function_exposures_for_implementation(
                    ctx.class_index,
                    package.def_id,
                    implementation,
                    &mut FxHashSet::default(),
                    &mut exposures,
                );
            }
        }
        if exposures.is_empty() {
            return Err(FlattenError::missing_function_selection_identity(
                reference.as_str(),
                "exact callable owner does not expose the selected implementation",
                span,
            ));
        }
    }
    // MLS 7.3/12.4: each replaceable function is its own element. When two
    // of the owner's functions select the same implementation (two
    // replaceable functions sharing one default), the declaration the call
    // names is the exposure; the others are not ambiguous with it.
    if exposures.len() > 1 && exposures.contains(&current_target) {
        return Ok(current_target);
    }
    // Resolve may have taken the call to the shared implementation rather
    // than to the declaration; the call's last part still names that
    // declaration (`world.air` is the function `air`), so it settles which
    // exposure the call makes.
    if exposures.len() > 1
        && let Some(leaf) = component_ref.parts().last()
    {
        let named: Vec<rumoca_core::DefId> = exposures
            .iter()
            .copied()
            .filter(|exposure| {
                ctx.class_index
                    .get(*exposure)
                    .is_some_and(|class| class.name.text.as_ref() == leaf.ident.as_str())
            })
            .collect();
        if let [exposure] = named.as_slice() {
            return Ok(*exposure);
        }
    }
    if current_target != implementation {
        exposures.insert(current_target);
    }
    match exposures.len() {
        0 => Ok(implementation),
        1 => Ok(*exposures
            .iter()
            .next()
            .expect("a singleton exact exposure set is nonempty")),
        _ => Err(FlattenError::missing_function_selection_identity(
            reference.as_str(),
            "callable owner has multiple exact exposures for the selected implementation",
            span,
        )),
    }
}

fn resolved_function_rewrite(
    reference: &rumoca_core::Reference,
    selection: FunctionSelection,
    display_name: Option<String>,
    ctx: &FunctionOverrideRewriteContext<'_>,
    span: rumoca_core::Span,
    missing_display_reason: &'static str,
) -> Result<ResolvedFunctionRewrite, FlattenError> {
    ctx.tree
        .def_map
        .get(&selection.implementation)
        .ok_or_else(|| {
            FlattenError::missing_function_selection_identity(
                reference.as_str(),
                missing_display_reason,
                span,
            )
        })?;
    Ok(ResolvedFunctionRewrite {
        display_name: display_name.unwrap_or_else(|| reference.as_str().to_string()),
        selection,
        modifier_slot: None,
        occurrence_identity: CallOccurrenceIdentity::SelectedImplementation,
        exposed_package: None,
        spell_exact_target: false,
    })
}

pub(super) fn exact_override_package_for_source_package<'a>(
    reference: &rumoca_core::Reference,
    source_package: rumoca_core::DefId,
    ctx: &'a FunctionOverrideRewriteContext<'a>,
    span: rumoca_core::Span,
) -> Result<Option<&'a OverrideTarget>, FlattenError> {
    let mut active = Vec::new();
    let mut inherited = Vec::new();
    for package in ctx.override_packages {
        let contains = exact_package_chain_contains_def_id(
            ctx.class_index,
            package.def_id,
            source_package,
            &mut FxHashSet::default(),
        )
        .map_err(|reason| {
            FlattenError::missing_function_selection_identity(reference.as_str(), reason, span)
        })?;
        if contains {
            inherited.push(package);
            if package.active {
                active.push(package);
            }
        }
    }
    // MLS 7.3: a call spelled through a package alias selects that alias's
    // package in this instance, even when the instance's redeclaration keeps
    // the alias name (`redeclare package Medium = Medium`) and so is not an
    // active override of its own; an enclosing scope's alias selecting the
    // same source package is a different binding.
    let prefix = reference
        .component_ref()
        .and_then(|component_ref| component_ref.component_scope().prefix_parts().last());
    let prefix_alias = prefix.map(|part| part.ident.as_str());
    let mut by_alias = inherited
        .iter()
        .filter(|package| Some(package.alias.as_str()) == prefix_alias);
    if let (Some(package), None) = (by_alias.next(), by_alias.next()) {
        return Ok(Some(*package));
    }
    // MLS §4.5.1: a short class definition without modifications
    // (`package Medium = ConstantPropertyLiquidWater`) denotes the class it
    // names, so selections that reach one package through its aliases are one.
    let selected = |def_id| package_alias_target(ctx.class_index, def_id).unwrap_or(def_id);
    // A bare call in M.P uses M's selection even when a sibling slot
    // redeclares the same base package (MLS §5.3, §7.3).
    if prefix.is_none()
        && let Some(package) = reference
            .instance_id()
            .and_then(|instance| ctx.component_members?.class_package(instance))
    {
        let selection = selected(package);
        if let Some(candidate) = inherited.iter().find(|p| selected(p.def_id) == selection) {
            return Ok(Some(*candidate));
        }
        if selection == selected(source_package) {
            return Ok(None);
        }
    }
    let has_active = !active.is_empty();
    let mut candidates = if has_active { active } else { inherited };
    let mut seen = FxHashSet::default();
    candidates.retain(|package| seen.insert(selected(package.def_id)));
    // A call already spelled through one of the selected packages
    // (`P.Gas.scale`, as a selection respells it) has made its selection: it
    // stays with that package when another alias in scope selects a different
    // one.
    let lexical = ctx.lexical_package_def_id.filter(|_| !has_active);
    for package in prefix.map(|part| part.def_id).into_iter().chain(lexical) {
        let selection = selected(package);
        if let Some(candidate) = candidates.iter().find(|p| selected(p.def_id) == selection) {
            return Ok(Some(*candidate));
        }
    }
    match candidates.as_slice() {
        [] => Ok(None),
        [package] => Ok(Some(*package)),
        _ => Err(FlattenError::missing_function_selection_identity(
            reference.as_str(),
            "function source package has multiple exact override package selections",
            span,
        )),
    }
}

/// Project a call through the scope's replaceable-function redeclares
/// (MLS §7.3): when the occurrence's exposed declaration is exactly the
/// slot a visible redeclare fills, the call selects the redeclared target
/// instead of the declared default.
///
/// The match is by exact slot `DefId`, never by name. A visible redeclare
/// whose slot identity did not resolve refuses the call whose leaf name it
/// governs: the compiler's obligation is to preserve the redeclared meaning
/// or to refuse, and silently selecting the declared default does neither.
fn exact_redeclared_function_rewrite(
    reference: &rumoca_core::Reference,
    selection: FunctionSelection,
    ctx: &FunctionOverrideRewriteContext<'_>,
    span: rumoca_core::Span,
) -> Result<Option<ResolvedFunctionRewrite>, FlattenError> {
    let (overrides, _) = ctx.function_override_scope(reference);
    let mut matches = overrides
        .into_iter()
        .flat_map(|map| map.values())
        .filter(|target| {
            target.class_type == rumoca_core::ClassType::Function
                && target.function_slot == FunctionSlot::Exact(selection.exposure)
        });
    let target = matches
        .next()
        .or_else(|| ctx.selected_owners?.function(selection.exposure));
    if matches.next().is_some() {
        return Err(FlattenError::missing_function_selection_identity(
            reference.as_str(),
            "replaceable function slot has multiple exact redeclare selections",
            span,
        ));
    }
    let Some(target) = target else {
        refuse_unresolved_function_redeclare(reference, ctx, span)?;
        return Ok(None);
    };
    let target_class = ctx.class_index.get(target.def_id).ok_or_else(|| {
        FlattenError::missing_function_selection_identity(
            reference.as_str(),
            "redeclared function target DefId is absent from the resolved class index",
            span,
        )
    })?;
    let implementation =
        exact_function_implementation(reference, target.def_id, target_class, ctx, span)?;
    if implementation == selection.implementation && target.def_id == selection.exposure {
        return Ok(None);
    }
    let projected = FunctionSelection {
        exposure: target.def_id,
        implementation,
    };
    let display_name = ctx
        .tree
        .def_map
        .get(&implementation)
        .cloned()
        .ok_or_else(|| {
            FlattenError::missing_function_selection_identity(
                reference.as_str(),
                "redeclared function implementation has no canonical display entry",
                span,
            )
        })?;
    let mut rewrite = resolved_function_rewrite(
        reference,
        projected,
        Some(display_name),
        ctx,
        span,
        "redeclared function implementation has no canonical display entry",
    )?;
    rewrite.modifier_slot = Some(selection.exposure);
    rewrite.spell_exact_target = true;
    Ok(Some(rewrite))
}

/// Fail closed when a visible function redeclare could govern this call but
/// carries no exact slot identity: the occurrence's leaf name is the alias
/// the redeclare fills, so honoring or ignoring it cannot be decided.
fn refuse_unresolved_function_redeclare(
    reference: &rumoca_core::Reference,
    ctx: &FunctionOverrideRewriteContext<'_>,
    span: rumoca_core::Span,
) -> Result<(), FlattenError> {
    let Some(leaf) = reference
        .component_ref()
        .and_then(|component_ref| component_ref.parts().last())
        .map(|part| part.ident.as_str())
    else {
        return Ok(());
    };
    let (overrides, _) = ctx.function_override_scope(reference);
    let governs = overrides
        .and_then(|map| map.get(leaf))
        .is_some_and(|target| {
            target.class_type == rumoca_core::ClassType::Function
                && target.function_slot == FunctionSlot::Unresolved
        });
    if governs {
        return Err(FlattenError::unhonored_function_redeclare(
            reference.as_str(),
            format!(
                "a redeclare selects `{leaf}` but its replaceable declaration slot has no exact resolved identity, so the call cannot be retargeted"
            ),
            span,
        ));
    }
    Ok(())
}

fn exact_package_function_rewrite(
    reference: &rumoca_core::Reference,
    selection: FunctionSelection,
    ctx: &FunctionOverrideRewriteContext<'_>,
    span: rumoca_core::Span,
) -> Result<Option<ResolvedFunctionRewrite>, FlattenError> {
    let Some(source_owner) = ctx.class_index.parent_def_id(selection.exposure) else {
        return Ok(None);
    };
    let member = exact_function_member_name(ctx.class_index, source_owner, selection.exposure)
        .map_err(|reason| {
            FlattenError::missing_function_selection_identity(reference.as_str(), reason, span)
        })?;
    let Some(member) = member else {
        return Ok(None);
    };
    let Some(package) =
        exact_override_package_for_source_package(reference, source_owner, ctx, span)?
    else {
        return Ok(None);
    };
    let exposure = exact_package_function_exposure(
        ctx.class_index,
        package.def_id,
        &member,
        &mut FxHashSet::default(),
    )
    .map_err(|reason| {
        FlattenError::missing_function_selection_identity(reference.as_str(), reason, span)
    })?
    .ok_or_else(|| {
        FlattenError::missing_function_selection_identity(
            reference.as_str(),
            "selected package does not expose the exact source function slot",
            span,
        )
    })?;
    let class_def = ctx.class_index.get(exposure).ok_or_else(|| {
        FlattenError::missing_function_selection_identity(
            reference.as_str(),
            "selected package function DefId is absent from the resolved class index",
            span,
        )
    })?;
    let implementation = exact_function_implementation(reference, exposure, class_def, ctx, span)?;
    let projected = FunctionSelection {
        exposure,
        implementation,
    };
    // A call spelled through a package alias is respelled through the package
    // its scope selects, whether that selection is a redeclare or the class's
    // own default. The source spelling (`Medium.density`) names one function
    // for the whole model, while two classes whose selections differ spell
    // their calls alike; the selected package's path names each one, and the
    // function is converted in that package's scope, where the formal types
    // resolve to the selected classes.
    //
    // An unqualified inherited call also needs the selected package path:
    // identical declaration/implementation IDs do not imply identical package
    // constants (for example, the dimensions of a medium function's inputs).
    //
    // A package whose function is still partial has selected nothing: the call
    // keeps its source spelling for the refusal that names it.
    let selects_implementation = ctx
        .class_index
        .get(projected.implementation)
        .is_some_and(|implementation| !implementation.partial);
    let respell_through_package = selects_implementation
        && reference
            .component_ref()
            .and_then(|component_ref| component_ref.component_scope().prefix_parts().last())
            .is_none_or(|prefix| prefix.ident == package.alias);
    if projected == selection && !respell_through_package {
        return Ok(None);
    }
    let mut rewrite = resolved_function_rewrite(
        reference,
        projected,
        Some(format!("{}.{}", package.name, member)),
        ctx,
        span,
        "selected package implementation has no canonical display entry",
    )?;
    rewrite.exposed_package = Some((package.name.clone(), package.def_id));
    Ok(Some(rewrite))
}

fn selected_package_call(
    reference: &rumoca_core::Reference,
    path: &rumoca_core::ComponentReference,
    class: &rumoca_ir_ast::ClassDef,
    ctx: &FunctionOverrideRewriteContext<'_>,
    span: rumoca_core::Span,
) -> Result<Option<ResolvedFunctionRewrite>, FlattenError> {
    let selected = ctx
        .selected_owners
        .and_then(|packages| packages.body_member(ctx.tree, ctx.class_index, path));
    let target = selected.or_else(|| {
        if !function_alias_requires_exact_selection(ctx.class_index, class) {
            return None;
        }
        SelectedOwners::of_call(ctx.tree, ctx.class_index, path)?.alias_member(
            ctx.tree,
            ctx.class_index,
            class,
        )
    });
    if let Some(implementation) = target {
        let mut rewrite = resolved_function_rewrite(
            reference,
            FunctionSelection {
                exposure: path.target_def_id(),
                implementation,
            },
            ctx.class_index
                .qualified_name(implementation)
                .map(str::to_owned),
            ctx,
            span,
            "selected package member has no canonical display entry",
        )?;
        rewrite.spell_exact_target = true;
        return Ok(Some(rewrite));
    }
    Ok(None)
}

pub(super) fn resolve_exact_function_rewrite(
    reference: &rumoca_core::Reference,
    is_constructor: bool,
    ctx: &FunctionOverrideRewriteContext<'_>,
    span: rumoca_core::Span,
) -> Result<Option<ResolvedFunctionRewrite>, FlattenError> {
    // A generated specialization already selects a concrete instance. Its
    // source declaration is provenance, not a fresh package selection.
    if reference.is_generated() && reference.resolved_function().is_some() {
        return Ok(None);
    }
    let Some(component_ref) = reference.component_ref() else {
        if reference.is_generated() {
            return Ok(None);
        }
        return Err(FlattenError::missing_function_selection_identity(
            reference.as_str(),
            "callable selection requires a structured occurrence identity",
            span,
        ));
    };
    let current_target = component_ref.target_def_id();
    // Predefined operators (MLS §3.7) — `inStream`, `actualStream`, `der`,
    // `sample`, ... — are Resolve scope members, not classes, and take their
    // own typed lowering path (stream-operator expansion, builtin-call
    // lowering). No replaceable-function selection is defined for them.
    if ctx.targets_predefined_callable(current_target) {
        return Ok(None);
    }
    if ctx
        .class_index
        .get(current_target)
        .is_some_and(callable_selects_no_function_implementation)
    {
        return Ok(None);
    }
    if is_constructor {
        return resolve_exact_constructor_rewrite(reference, current_target, ctx, span).map(Some);
    }
    let target_class = ctx.class_index.get(current_target).ok_or_else(|| {
        FlattenError::missing_function_selection_identity(
            reference.as_str(),
            "callable target DefId is absent from the resolved class index",
            span,
        )
    })?;
    if target_class.class_type != rumoca_core::ClassType::Function
        && let Some(selection) =
            exact_external_object_constructor_selection(reference, current_target, ctx, span)?
    {
        let mut rewrite = resolved_function_rewrite(
            reference,
            selection,
            None,
            ctx,
            span,
            "ExternalObject constructor has no canonical display entry",
        )?;
        rewrite.occurrence_identity = CallOccurrenceIdentity::ExposedDeclaration;
        return Ok(Some(rewrite));
    }
    if let Some(rewrite) = selected_package_call(reference, component_ref, target_class, ctx, span)?
    {
        return Ok(Some(rewrite));
    }
    if let Some(redeclared) = extends_redeclared_member(component_ref, ctx) {
        let selection = FunctionSelection {
            exposure: redeclared,
            implementation: redeclared,
        };
        return resolved_function_rewrite(
            reference,
            selection,
            None,
            ctx,
            span,
            "redeclared function has no canonical display entry",
        )
        .map(Some);
    }
    let implementation =
        exact_function_implementation(reference, current_target, target_class, ctx, span)?;
    let exposure = exact_function_exposure(
        reference,
        component_ref,
        current_target,
        implementation,
        ctx,
        span,
    )?;
    let selection = FunctionSelection {
        exposure,
        implementation,
    };
    if let Some(rewrite) = exact_redeclared_function_rewrite(reference, selection, ctx, span)? {
        return Ok(Some(rewrite));
    }
    if let Some(rewrite) = exact_package_function_rewrite(reference, selection, ctx, span)? {
        return Ok(Some(rewrite));
    }
    resolved_function_rewrite(
        reference,
        selection,
        None,
        ctx,
        span,
        "selected implementation has no canonical display entry",
    )
    .map(Some)
}

/// The function a call's package redeclares under the call's leaf in one of
/// its extends clauses (MLS §7.3: `package D extends M(redeclare function f =
/// g)` makes `D.f` the function g), while Resolve identified the call with
/// the f the package inherits.
fn extends_redeclared_member(
    component_ref: &rumoca_core::ComponentReference,
    ctx: &FunctionOverrideRewriteContext<'_>,
) -> Option<rumoca_core::DefId> {
    let prefix = component_ref.component_scope().prefix_parts().last()?;
    let owner = exact_prefix_owner_def_id(ctx.class_index, prefix.def_id)?;
    let owner_class = ctx.class_index.get(owner)?;
    let owner_name = ctx.class_index.qualified_name(owner)?;
    let leaf = component_ref.parts().last()?;
    super::redeclare_aliases::extends_class_redeclare_target(
        ctx.tree,
        ctx.class_index,
        owner_class,
        owner_name,
        leaf.ident.as_str(),
    )
    .filter(|target| target.class_type == rumoca_core::ClassType::Function)?
    .def_id
}
