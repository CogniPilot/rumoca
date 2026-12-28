//! The redeclarations of an extends clause (MLS 3.7 §7.3): which elements the
//! clause brings, what its redeclarations state, and their application after
//! the merge.

use super::*;

/// Name of the component an extends modification modifies, when a redeclaration
/// appears anywhere inside that modification (MLS §7.3).
///
/// `extends Wrap(h(redeclare C a[2]))` carries the redeclaration one level down:
/// the extends modification itself is an ordinary modification of `h`, and the
/// redeclare flag lives on the nested class-modification argument.
/// [`collect_redeclarations`] only reads redeclarations written directly on an
/// extends modification, so for this nested form neither the redeclared type nor
/// its dimensions are consumed. The enclosing component `h` is what must be
/// recorded — everything instantiated beneath it inherits the dropped
/// dimensions.
pub(super) fn enclosing_component_of_nested_redeclare(
    modification: &ast::ExtendModification,
) -> Option<&str> {
    let ast::Expression::ClassModification { target, .. } = &modification.expr else {
        return None;
    };
    if !expression_contains_redeclare(&modification.expr) {
        return None;
    }
    target.parts.first().map(|part| part.ident.text.as_ref())
}

/// What an `extends` modification's redeclarations state about the inherited
/// components they replace (MLS §7.3).
struct CollectedRedeclarations {
    /// Redeclared component name -> new type name, for the redeclarations whose
    /// type this phase could extract.
    types: IndexMap<String, String>,
    /// Redeclared component name -> the package the new type is named through
    /// (`WithB` in `redeclare Lie.WithB.Element e`), for the redeclarations
    /// whose type reference names one.
    packages: IndexMap<String, DefId>,
    /// Redeclared component name -> the array dimensions the redeclaration
    /// states, for the redeclarations that state any.
    ///
    /// A missing entry means the redeclaration wrote no subscripts at all,
    /// which is not the same as declaring it scalar: MLS §7.3 leaves the
    /// replaced declaration's dimensions standing in that case, so only the
    /// entries present here reshape anything (see
    /// [`apply_redeclared_dimensions`]).
    dims: IndexMap<String, Vec<ast::Subscript>>,
    /// Every inherited component an extends modification redeclared, including
    /// the ones that contributed no type change.
    components: IndexSet<String>,
    /// The components this clause itself replaces (`redeclare T c`).
    replaced: IndexSet<String>,
    /// The replaced components declared `final` by their redeclaration
    /// (`redeclare final T c`, MLS 3.7 §7.2.6).
    finals: IndexSet<String>,
}

/// The array dimensions a redeclare modification states, if any.
///
/// The parser keeps them on the redeclared name's own `ComponentRefPart`
/// (`redeclare C a[2]` -> target `a[2]`), so an empty subscript list and an
/// absent one are both reported as "stated nothing".
fn redeclared_dimensions(modification: &ast::ExtendModification) -> Option<Vec<ast::Subscript>> {
    let ast::Expression::Modification { target, .. } = &modification.expr else {
        return None;
    };
    let subs = target.parts.first()?.subs.as_ref()?;
    (!subs.is_empty()).then(|| subs.clone())
}

/// A redeclaration naming no component the clause brings names a nested class
/// of the extended class (MLS 3.7 §7.3), checked as such, or nothing, which is
/// refused (§7.2).
fn check_class_redeclaration(
    tree: &ast::ClassTree,
    class: &ast::ClassDef,
    target_name: &str,
    new_type: Option<&str>,
    modification: &ast::ExtendModification,
    span: Span,
) -> InstantiateResult<()> {
    let Some(redeclared_class) = find_nested_class_in_hierarchy(tree, class, target_name) else {
        return Err(Box::new(InstantiateError::invalid_mod_path(
            format!("{target_name} (not an element of the extended class)"),
            span,
        )));
    };
    validate_class_redeclaration(
        tree,
        redeclared_class,
        target_name,
        new_type,
        &crate::type_overrides::class_redeclare_modifier_args(&modification.expr),
        span,
    )?;
    let replacement = new_type
        .and_then(|name| tree.name_map.get(name))
        .and_then(|def_id| tree.get_class_by_def_id(*def_id));
    if let Some(replacement) = replacement {
        refuse_redeclared_short_class_reads(tree, replacement)?;
    }
    Ok(())
}

fn collect_redeclarations(
    tree: &ast::ClassTree,
    class: &ast::ClassDef,
    components: &IndexMap<String, ast::Component>,
    clause: ClauseComponents<'_>,
    extend: &ast::Extend,
    extend_span: Span,
) -> InstantiateResult<CollectedRedeclarations> {
    let element = |name: &str| {
        clause
            .brought
            .contains(name)
            .then(|| components.get(name))
            .flatten()
    };
    let mut redeclare_types = IndexMap::default();
    let mut redeclare_packages = IndexMap::default();
    let mut redeclare_dims: IndexMap<String, Vec<ast::Subscript>> = IndexMap::default();
    let mut redeclared_components: IndexSet<String> = IndexSet::new();
    let mut replaced = IndexSet::new();
    let mut finals = IndexSet::new();
    let mut validation_error: Option<Box<InstantiateError>> = None;

    walk_extend_modifications(extend, |modification| {
        // MLS §7.3: a redeclaration may sit *inside* an ordinary component
        // modification of the extends clause — `extends Wrap(h(redeclare C
        // a[2]))` modifies `h` and redeclares `h.a`. Only the outer `h(...)`
        // reaches this walk, so the redeclaration is recorded against `h`, the
        // enclosing component whose subtree inherits the dropped dimensions.
        if !modification.redeclare
            && let Some(enclosing) = enclosing_component_of_nested_redeclare(modification)
            && element(enclosing).is_some()
        {
            redeclared_components.insert(enclosing.to_string());
        }
        let Some((target_name, _value_expr)) = redeclare_target_value(modification) else {
            return;
        };
        if validation_error.is_some() {
            return;
        }
        let target_name_owned = target_name.to_string();
        let new_type = extract_redeclare_type_qualified(&modification.expr, tree);
        let span = match redeclare_target_span(tree, &target_name_owned, modification, extend_span)
        {
            Ok(span) => span,
            Err(err) => {
                validation_error = Some(err);
                return;
            }
        };
        let Some(component) = element(&target_name_owned) else {
            if let Err(err) = check_class_redeclaration(
                tree,
                class,
                &target_name_owned,
                new_type.as_deref(),
                modification,
                span,
            ) {
                validation_error = Some(err);
            }
            return;
        };

        // MLS 3.7 §5.6.1.4: an element an earlier extends clause brought too
        // is one element of the merged class. Redeclaring it through this
        // clause alone would give that name two different declarations.
        if clause.earlier.contains(&target_name_owned) {
            validation_error = Some(Box::new(InstantiateError::conflicting_inheritance(
                target_name_owned.clone(),
                "previous base",
                extend.base_name.to_string(),
                span,
            )));
            return;
        }
        if let Err(err) = validate_redeclaration(
            tree,
            component,
            &target_name_owned,
            new_type.as_deref(),
            span,
        ) {
            validation_error = Some(err);
            return;
        }

        redeclared_components.insert(target_name_owned.clone());
        replaced.insert(target_name_owned.clone());
        if modification.final_ {
            finals.insert(target_name_owned.clone());
        }
        // MLS §7.3: the redeclaration's own array dimensions, when it states
        // any, describe the component it replaces. Record them even when the
        // new type could not be extracted — the shape is stated independently
        // of whether this phase can name the type.
        if let Some(dims) = redeclared_dimensions(modification) {
            redeclare_dims.insert(target_name_owned.clone(), dims);
        }
        if let Some(package) = redeclare_type_reference(&modification.expr)
            .and_then(crate::nested_scope::written_type_package)
        {
            redeclare_packages.insert(target_name_owned.clone(), package);
        }
        if let Some(new_type_name) = new_type {
            redeclare_types.insert(target_name_owned, new_type_name);
        }
    });

    if let Some(err) = validation_error {
        return Err(err);
    }

    Ok(CollectedRedeclarations {
        types: redeclare_types,
        packages: redeclare_packages,
        dims: redeclare_dims,
        components: redeclared_components,
        replaced,
        finals,
    })
}

/// The components an extends clause brings, those the clauses before it
/// already brought, and those the clauses before it redeclared.
#[derive(Clone, Copy)]
pub(super) struct ClauseComponents<'a> {
    pub(super) brought: &'a IndexSet<String>,
    pub(super) earlier: &'a IndexSet<String>,
    pub(super) redeclared_earlier: &'a IndexSet<String>,
}

/// The components an extends clause brings: the base's own and those the base
/// inherits, less the ones its `break` deselects (MLS 3.7 §7.1, §7.4).
pub(super) fn brought_component_names(
    base_class: &ast::ClassDef,
    base_inherited: &InheritedContent,
    extend: &ast::Extend,
) -> IndexSet<String> {
    base_class
        .components
        .keys()
        .chain(base_inherited.components.keys())
        .filter(|name| !extend.break_names.contains(*name))
        .cloned()
        .collect()
}

/// MLS 3.7 §7.3: an extends clause's redeclarations replace the elements the
/// clause brought, whether the base declares them, inherits them, or already
/// redeclared them (§7.3.3). They are applied after the merge, at the point
/// where value modifications reach inherited elements too
/// ([`apply_extends_modifications`]). Returns the components the clause
/// replaced.
pub(super) fn apply_extends_redeclarations(
    tree: &ast::ClassTree,
    target: &mut InheritedContent,
    base_class: &ast::ClassDef,
    extend: &ast::Extend,
    clause: ClauseComponents<'_>,
) -> InstantiateResult<IndexSet<String>> {
    let extend_span = location_to_span(&extend.location, &tree.source_map, "extends clause")?;
    // MLS 3.7 §5.6.1.4: an element an earlier clause redeclared is one element
    // with the one this clause brings again unredeclared; the merged class
    // would give the name two different declarations.
    if let Some(name) = clause
        .brought
        .iter()
        .find(|name| clause.redeclared_earlier.contains(*name))
    {
        return Err(Box::new(InstantiateError::conflicting_inheritance(
            name.clone(),
            "previous base",
            extend.base_name.to_string(),
            extend_span,
        )));
    }
    let redeclarations = collect_redeclarations(
        tree,
        base_class,
        &target.components,
        clause,
        extend,
        extend_span,
    )?;

    // MLS §7.3: record every redeclared inherited component *before* applying
    // the type changes. The redeclared type and its array dimensions are
    // consumed below; anything else the redeclaration stated is still lost
    // here, and the mark keeps later phases from reading the surviving
    // declaration as evidence about the source.
    //
    // Presence remains separate from whether a nested component redeclaration
    // was actually applied; that uncertainty is marked when nested modifiers
    // are merged below.
    for comp_name in &redeclarations.components {
        if let Some(comp) = target.components.get_mut(comp_name) {
            comp.redeclared_by_modification = true;
        }
    }

    // MLS §7.3: a redeclaration is a whole declaration, so the dimensions it
    // states replace the replaced declaration's. This is keyed independently of
    // the type changes below, because a redeclaration states its shape whether
    // or not this phase could extract its type.
    for (comp_name, dims) in &redeclarations.dims {
        if let Some(comp) = target.components.get_mut(comp_name) {
            apply_redeclared_dimensions(comp, dims);
        }
    }

    // MLS §7.3: Apply redeclared types to inherited components
    // This updates the component's type so that instantiation uses the new type's fields
    for (comp_name, new_type_name) in &redeclarations.types {
        if let Some(comp) = target.components.get_mut(comp_name) {
            comp.type_name = rumoca_ir_ast::Name::from_string(new_type_name);
            comp.type_def_id = tree.name_map.get(new_type_name).copied().or_else(|| {
                // Try with shorter name (last segment) for unqualified lookups
                let short_name = path_utils::class_name_leaf(new_type_name);
                tree.name_map.get(short_name).copied()
            });
            let declaring_package = comp
                .type_def_id
                .filter(|_| comp.type_name.name.len() > 1)
                .and_then(|type_def_id| {
                    crate::nested_scope::declaring_class_def_id(tree, type_def_id)
                });
            comp.type_package_def_id = redeclarations
                .packages
                .get(comp_name)
                .copied()
                .or(declaring_package);

            // MLS §7.3.2: the replacement keeps the constraining-clause modifiers,
            // not the replaced declaration's own (#1001).
            crate::component_redeclarations::drop_replaced_declaration_modifiers(comp);
            activate_constrainedby_defaults(tree, comp)?;
        }
    }

    // MLS 3.7 §7.2.6: `redeclare final T c` makes the replacement final, so a
    // later modification or redeclaration of `c` is refused.
    for comp_name in &redeclarations.finals {
        if let Some(comp) = target.components.get_mut(comp_name) {
            comp.is_final = true;
        }
    }

    Ok(redeclarations.replaced)
}
