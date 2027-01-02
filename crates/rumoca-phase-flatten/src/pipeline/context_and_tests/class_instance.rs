//! Class instance lowering: equations, initial equations, and algorithm
//! sections of one instantiated class become flat model entries with import
//! scopes, override rewriting, and reference scopes applied.

use super::*;

/// Process a class instance to extract equations and algorithms.
pub(crate) fn process_class_instance(
    ctx: &mut Context,
    flat: &mut Model,
    class_data: &ClassInstanceData,
    class_def_id: Option<rumoca_core::DefId>,
    component_override_map: &ComponentOverrideMap,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
) -> Result<(), FlattenError> {
    let previous_class_scope = ctx.current_class_scope_path.clone();
    let previous_class_instance = ctx.current_class_instance_id;
    ctx.current_class_scope_path = class_def_id.and_then(|id| tree.def_map.get(&id).cloned());
    ctx.current_class_instance_id = Some(class_data.instance_id);
    let result = process_class_instance_body(
        ctx,
        flat,
        class_data,
        component_override_map,
        tree,
        class_index,
    );
    ctx.current_class_scope_path = previous_class_scope;
    ctx.current_class_instance_id = previous_class_instance;
    result
}

fn process_class_instance_body(
    ctx: &mut Context,
    flat: &mut Model,
    class_data: &ClassInstanceData,
    component_override_map: &ComponentOverrideMap,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
) -> Result<(), FlattenError> {
    let prefix = &class_data.qualified_name;
    let class_scope = class_data.qualified_name.to_component_path();
    let (override_packages, override_functions) =
        override_context_for_component_path(&class_scope, component_override_map);
    // MLS §5.4: a call through an `outer` receiver takes its function's
    // modifier actuals from the matching inner. Without the instance members
    // the receiver falls back to its bare spelling and reads a same-named
    // top-level element or the outer class's defaults.
    let component_members = std::sync::Arc::clone(&ctx.component_members);
    // A bare call in an inherited model belongs to the package through
    // which this instance acquired its type (MLS §7.3). Two such instances
    // can share the model declaration and select distinct package constants.
    let package = class_data
        .owner_component_id
        .and_then(|owner| ctx.component_constant_package(owner));
    let rewrite_ctx = FunctionOverrideRewriteContext::new(
        tree,
        class_index,
        override_packages,
        override_functions,
    )
    .with_active_scope(class_scope)
    .with_lexical_package_def_id(package)
    .with_component_member_scope(&component_members)
    .with_component_overrides(component_override_map);
    let override_package_names = override_package_names(override_packages);
    let override_aliases = override_aliases(override_packages);
    let owner_instance_path = ctx.algorithm_owner_instance_path(class_data)?;

    // Branch selections instantiation made by evaluating a parameter guard
    // (SPEC_0040 DAE-C22), qualified like the equations of this instance.
    for selection in &class_data.parameter_branch_selections {
        flat.parameter_branch_selections
            .push(equations::parameter_branch_selection(
                flat::StructuralParameterUse::BranchSelection,
                &selection.conditions,
                prefix,
                selection.span,
            ));
    }

    let sections = ClassSections {
        class_data,
        tree,
        class_index,
        rewrite: rewrite_ctx,
        override_package_names,
        override_aliases,
        owner_instance_path,
    };
    sections.lower_equations(ctx, flat)?;
    flat.algorithms
        .extend(sections.lower_algorithms(ctx, &class_data.algorithms)?);
    flat.initial_algorithms
        .extend(sections.lower_algorithms(ctx, &class_data.initial_algorithms)?);
    Ok(())
}

/// All sections of one instance share its member selections and lexical package.
/// Imports still follow the source scope of each equation or statement block.
struct ClassSections<'a> {
    class_data: &'a ClassInstanceData,
    tree: &'a ClassTree,
    class_index: &'a rumoca_ir_ast::ClassDefIndex<'a>,
    rewrite: FunctionOverrideRewriteContext<'a>,
    override_package_names: Vec<String>,
    override_aliases: Vec<(String, String)>,
    owner_instance_path: Vec<rumoca_core::ComponentRefPart>,
}

impl ClassSections<'_> {
    fn lower_equations(&self, ctx: &mut Context, flat: &mut Model) -> Result<(), FlattenError> {
        for eq in &self.class_data.equations {
            let lowered =
                self.lower_equation(ctx, eq, equations::EquationSection::Ordinary(flat))?;
            let base = flat.equations.len();
            for equation in lowered.equations {
                flat.add_equation(equation);
            }
            for mut family in lowered.structured_equations {
                family.first_equation_index += base;
                flat.add_structured_equation(family);
            }
            flat.assert_equations.extend(lowered.assert_equations);
            flat.when_chains.extend(lowered.when_chains);
            flat.definite_roots.extend(lowered.definite_roots);
            flat.branches.extend(lowered.branches);
            flat.potential_roots.extend(lowered.potential_roots);
            flat.parameter_branch_selections
                .extend(lowered.parameter_branch_selections);
        }
        for eq in &self.class_data.initial_equations {
            let lowered = self.lower_equation(ctx, eq, equations::EquationSection::Initial)?;
            let base = flat.initial_equations.len();
            for equation in lowered.equations {
                flat.add_initial_equation(equation);
            }
            for mut family in lowered.structured_equations {
                family.first_equation_index += base;
                flat.add_initial_structured_equation(family);
            }
            flat.initial_assert_equations
                .extend(lowered.assert_equations);
            flat.parameter_branch_selections
                .extend(lowered.parameter_branch_selections);
            flat.when_chains.extend(lowered.when_chains);
        }
        Ok(())
    }

    fn lower_equation(
        &self,
        ctx: &mut Context,
        source: &rumoca_ir_ast::InstanceEquation,
        section: equations::EquationSection<'_>,
    ) -> Result<equations::FlattenedEquations, FlattenError> {
        set_class_instance_imports_for_scope(
            ctx,
            self.class_data,
            self.tree,
            self.class_index,
            ImportScope {
                source_scope: source.source_scope.as_ref(),
                source_scope_id: source.source_scope_id,
                span: source.span,
            },
            &self.override_package_names,
            &self.override_aliases,
        )?;
        let eq = self.rewrite.mark_instance_equation(source);
        let initial = matches!(section, equations::EquationSection::Initial);
        let initial_when_error = || {
            FlattenError::unsupported_equation(
                "when-equations are not allowed in initial equations (MLS §8.6)",
                eq.span,
            )
        };
        // EQN-006 applies both to direct when-equations and to those exposed
        // by nested loops and conditionals. Terminate routing happens later.
        if initial && matches!(&eq.equation, rumoca_ir_ast::Equation::When(_)) {
            return Err(initial_when_error());
        }
        let mut lowered = equations::flatten_equation_with_def_map(
            ctx,
            &eq,
            &self.class_data.qualified_name,
            Some(&self.tree.def_map),
            section,
        )?;
        if initial && !lowered.when_chains.is_empty() {
            return Err(initial_when_error());
        }
        lowered.route_branch_terminates(initial);
        let instance = self.class_data.instance_id;
        attach_equation_reference_scopes(&mut lowered, instance)?;
        rewrite_function_overrides_in_flattened(&mut lowered, &self.rewrite)?;
        record_component_occurrences(&mut lowered.equations, &eq, instance, self.tree);
        Ok(lowered)
    }

    fn lower_algorithms(
        &self,
        ctx: &mut Context,
        sections: &[Vec<InstanceStatement>],
    ) -> Result<Vec<Algorithm>, FlattenError> {
        let Self {
            class_data,
            tree,
            class_index,
            ..
        } = *self;
        let prefix = &class_data.qualified_name;
        let mut lowered = Vec::with_capacity(sections.len());
        for inst_algs in sections {
            set_class_instance_imports_for_statement_block(
                ctx,
                class_data,
                tree,
                class_index,
                inst_algs,
                &self.override_package_names,
                &self.override_aliases,
            )?;
            let inst_algs = self.rewrite.mark_instance_statements(inst_algs);
            let instance_name = ctx.instance_name_for_prefix(prefix);
            let mut flat_alg = flatten_algorithm_section(
                &inst_algs,
                prefix,
                &ctx.current_imports,
                &tree.source_map,
                instance_name.as_deref(),
                ctx.predefined_string_declaration,
                class_index.predefined().intrinsics(),
            )?;
            algorithms::qualify_write_targets_with_owner_path(
                &mut flat_alg,
                &self.owner_instance_path,
            )?;
            attach_statement_reference_scopes(&mut flat_alg.statements, class_data.instance_id)?;
            rewrite_function_overrides_in_algorithm(&mut flat_alg, &self.rewrite)?;
            lowered.push(flat_alg);
        }
        Ok(lowered)
    }
}

fn attach_equation_reference_scopes(
    flattened: &mut equations::FlattenedEquations,
    instance_scope: rumoca_core::InstanceId,
) -> Result<(), FlattenError> {
    for equation in &mut flattened.equations {
        attach_reference_scope(&mut equation.residual, instance_scope)?;
    }
    for family in &mut flattened.structured_equations {
        if let Some(template) = family.template.as_mut() {
            for expression in &mut template.body {
                attach_reference_scope(expression, instance_scope)?;
            }
        }
    }
    for assertion in &mut flattened.assert_equations {
        attach_reference_scope(&mut assertion.condition, instance_scope)?;
        attach_reference_scope(&mut assertion.message, instance_scope)?;
        if let Some(level) = assertion.level.as_mut() {
            attach_reference_scope(level, instance_scope)?;
        }
    }
    for chain in &mut flattened.when_chains {
        attach_when_chain_reference_scopes(chain, instance_scope)?;
    }
    Ok(())
}

/// Flatten an algorithm section.
///
/// Per SPEC_0007 / MLS §11: algorithms are preserved as structured statements,
/// with variable names qualified and outputs identified.
pub(crate) fn flatten_algorithm_section(
    statements: &[InstanceStatement],
    prefix: &QualifiedName,
    imports: &qualify::ImportMap,
    source_map: &rumoca_core::SourceMap,
    instance_name: Option<&str>,
    predefined_string_declaration: Option<rumoca_core::DefId>,
    predefined_intrinsics: ast::PredefinedIntrinsicIds,
) -> Result<Algorithm, FlattenError> {
    let span = statements
        .iter()
        .map(|statement| statement.span)
        .find(|span| !span.is_dummy())
        .ok_or_else(|| {
            FlattenError::missing_source_context(format!(
                "algorithm section for `{}` has no statement source span",
                prefix.to_flat_string()
            ))
        })?;

    let raw_statements: Vec<_> = statements.iter().map(|s| s.statement.clone()).collect();

    let origin = format!("algorithm from {}", prefix.to_flat_string());
    let no_locals: std::collections::HashSet<String> = std::collections::HashSet::new();

    // Use the algorithms module for qualification and output extraction
    algorithms::flatten_algorithm_section(
        &raw_statements,
        algorithms::AlgorithmSectionContext {
            prefix,
            imports,
            initial_locals: &no_locals,
            source_map: Some(source_map),
            instance_name,
            predefined_string_declaration,
            predefined_intrinsics,
        },
        algorithms::AlgorithmSectionMetadata::new(span, origin),
    )
}

/// Tag each scalar view of one instantiated class equation with the class equation
/// and the component it was instantiated for, so repeated component structure is
/// carried rather than rediscovered. Equations without a resolved declaring class
/// stay untagged.
fn record_component_occurrences(
    equations: &mut [rumoca_ir_flat::Equation],
    inst_eq: &rumoca_ir_ast::InstanceEquation,
    instance: rumoca_core::InstanceId,
    tree: &ClassTree,
) {
    let Some(class) = inst_eq
        .source_scope_id
        .and_then(|scope| tree.scope_to_class.get(&scope).copied())
    else {
        return;
    };
    let class_equation = rumoca_core::ClassEquation {
        class,
        span: inst_eq.span,
    };
    for (equation, view) in equations.iter_mut().zip(0u32..) {
        equation.occurrence = Some(rumoca_core::ComponentOccurrence {
            class_equation,
            instance,
            view,
        });
    }
}
