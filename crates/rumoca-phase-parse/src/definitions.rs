//! Conversion for class definitions and composition structures.

use super::expressions::ExpressionList;
use super::helpers::{cover_location, merge_spans, span_location, token_span};
use super::sections::{AlgorithmSection, EquationSection};
use crate::errors::semantic_error_from_token;
use crate::generated::modelica_grammar_trait;
use crate::take_cell::TakeCell;
use rumoca_ir_ast::AstIndexMap as IndexMap;
use std::sync::Arc;

/// Extract modifiers from an optional extends class specifier.
fn extract_extends_modifiers(
    opt: &Option<modelica_grammar_trait::ExtendsClassSpecifierOpt>,
) -> Vec<rumoca_ir_ast::ExtendModification> {
    let Some(class_mod) = opt else {
        return vec![];
    };
    let Some(arg_list) = &class_mod.class_modification.class_modification_opt else {
        return vec![];
    };
    // Zip the three parallel arrays into ExtendModification structs
    arg_list
        .argument_list
        .args
        .iter()
        .zip(arg_list.argument_list.each_flags.iter())
        .zip(arg_list.argument_list.final_flags.iter())
        .zip(arg_list.argument_list.redeclare_flags.iter())
        .map(
            |(((expr, &each), &final_), &redeclare)| rumoca_ir_ast::ExtendModification {
                expr: expr.clone(),
                each,
                final_,
                redeclare,
            },
        )
        .collect()
}

/// Extract enumeration literals from an EnumClassSpecifierGroup.
fn extract_enum_literals(
    group: &modelica_grammar_trait::EnumClassSpecifierGroup,
) -> Vec<rumoca_ir_ast::EnumLiteral> {
    let modelica_grammar_trait::EnumClassSpecifierGroup::EnumClassSpecifierOpt(opt) = group else {
        return vec![]; // Colon case: enumeration(:)
    };
    let Some(list_opt) = &opt.enum_class_specifier_opt else {
        return vec![];
    };
    let list = &list_opt.enum_list;

    let mut literals = vec![make_enum_literal(&list.enumeration_literal)];
    for item in &list.enum_list_list {
        literals.push(make_enum_literal(&item.enumeration_literal));
    }
    literals
}

/// Create an EnumLiteral from an EnumerationLiteral grammar node.
fn make_enum_literal(
    lit: &modelica_grammar_trait::EnumerationLiteral,
) -> rumoca_ir_ast::EnumLiteral {
    rumoca_ir_ast::EnumLiteral {
        ident: lit.ident.clone(),
        description: lit.description.description_string.tokens.clone(),
    }
}

/// Extract causality from a BasePrefix.
fn extract_causality_from_base_prefix(
    base_prefix: &modelica_grammar_trait::BasePrefix,
) -> rumoca_core::Causality {
    let Some(opt) = &base_prefix.base_prefix_opt else {
        return rumoca_core::Causality::Empty;
    };
    match &*opt.base_prefix_opt_group {
        modelica_grammar_trait::BasePrefixOptGroup::Input(inp) => {
            rumoca_core::Causality::Input(inp.input.input.clone().into())
        }
        modelica_grammar_trait::BasePrefixOptGroup::Output(out) => {
            rumoca_core::Causality::Output(out.output.output.clone().into())
        }
    }
}

/// Extract array subscripts from TypeClassSpecifierOpt.
fn extract_type_array_subscripts(
    opt: &Option<modelica_grammar_trait::TypeClassSpecifierOpt>,
) -> Vec<rumoca_ir_ast::Subscript> {
    opt.as_ref()
        .map(|o| o.array_subscripts.subscripts.clone())
        .unwrap_or_default()
}

/// Extract modifications from TypeClassSpecifierOpt0.
fn extract_type_class_mods(
    opt: &Option<modelica_grammar_trait::TypeClassSpecifierOpt0>,
) -> Vec<rumoca_ir_ast::ExtendModification> {
    let Some(class_mod_opt0) = opt else {
        return vec![];
    };
    let Some(arg_list) = &class_mod_opt0.class_modification.class_modification_opt else {
        return vec![];
    };
    // Zip the three parallel arrays into ExtendModification structs
    arg_list
        .argument_list
        .args
        .iter()
        .zip(arg_list.argument_list.each_flags.iter())
        .zip(arg_list.argument_list.final_flags.iter())
        .zip(arg_list.argument_list.redeclare_flags.iter())
        .map(
            |(((expr, &each), &final_), &redeclare)| rumoca_ir_ast::ExtendModification {
                expr: expr.clone(),
                each,
                final_,
                redeclare,
            },
        )
        .collect()
}

/// Collect named arguments recursively for partial function applications (MLS §12.4.2.1).
fn collect_named_args(
    named_args: &modelica_grammar_trait::NamedArguments,
    mods: &mut Vec<rumoca_ir_ast::Expression>,
) -> anyhow::Result<()> {
    let arg = &named_args.named_argument;
    let lhs = rumoca_ir_ast::Expression::ComponentReference(rumoca_ir_ast::ComponentReference {
        parts: vec![rumoca_ir_ast::ComponentRefPart {
            ident: arg.ident.clone(),
            subs: None,
            def_id: None,
        }],
        local: false,
        span: token_span(&arg.ident)?,
        qualified_display_name: None,
    });
    let rhs = (*arg.function_argument).clone();
    mods.push(rumoca_ir_ast::Expression::Binary {
        op: rumoca_core::OpBinary::Assign,
        span: merge_spans(lhs.span(), rhs.span()),
        lhs: Arc::new(lhs),
        rhs: Arc::new(rhs),
    });
    if let Some(opt) = &named_args.named_arguments_opt {
        collect_named_args(&opt.named_arguments, mods)?;
    }
    Ok(())
}

/// Extract partial application modifications from FunctionPartialApplicationOpt.
fn extract_partial_app_mods(
    opt: &Option<modelica_grammar_trait::FunctionPartialApplicationOpt>,
) -> anyhow::Result<Vec<rumoca_ir_ast::Expression>> {
    let Some(args_opt) = opt else {
        return Ok(Vec::new());
    };
    let mut modifications = Vec::new();
    collect_named_args(&args_opt.named_arguments, &mut modifications)?;
    Ok(modifications)
}

/// Merge components into composition, checking for duplicates.
/// Returns Err if a duplicate is found.
fn merge_components(
    target: &mut IndexMap<String, rumoca_ir_ast::Component>,
    source: IndexMap<String, rumoca_ir_ast::Component>,
    set_protected: bool,
) -> Result<(), anyhow::Error> {
    for (name, mut component) in source {
        if let Some(existing) = target.get(&name) {
            return Err(semantic_error_from_token(
                format!(
                    "Duplicate declaration of '{}' at line {} (first declared at line {})",
                    name,
                    component.name_token.location.start_line,
                    existing.name_token.location.start_line
                ),
                &component.name_token,
            ));
        }
        if set_protected {
            component.is_protected = true;
        }
        target.insert(name, component);
    }
    Ok(())
}

/// Merge classes into composition, optionally marking as protected.
fn merge_classes(
    target: &mut IndexMap<String, rumoca_ir_ast::ClassDef>,
    source: IndexMap<String, rumoca_ir_ast::ClassDef>,
    set_protected: bool,
) {
    for (name, mut class) in source {
        if set_protected {
            class.is_protected = true;
        }
        target.insert(name, class);
    }
}

/// Merge extends clauses into composition, optionally marking them as protected.
fn merge_extends(
    target: &mut Vec<rumoca_ir_ast::Extend>,
    mut source: Vec<rumoca_ir_ast::Extend>,
    set_protected: bool,
) {
    if set_protected {
        for extend in &mut source {
            extend.is_protected = true;
        }
    }
    target.extend(source);
}

/// Process equation section, adding equations to appropriate list.
fn process_equation_section(comp: &mut CompositionPayload, sec: &EquationSection) {
    for eq in &sec.equations {
        if sec.initial {
            comp.initial_equations.push(eq.clone());
        } else {
            comp.equations.push(eq.clone());
        }
    }
    // Store keyword tokens (only store the first occurrence)
    let keyword = sec
        .initial_keyword
        .clone()
        .unwrap_or(sec.equation_keyword.clone());
    if sec.initial && comp.initial_equation_keyword.is_none() {
        comp.initial_equation_keyword = Some(keyword);
    } else if !sec.initial && comp.equation_keyword.is_none() {
        comp.equation_keyword = Some(sec.equation_keyword.clone());
    }
}

/// Process algorithm section, adding algorithms to appropriate list.
fn process_algorithm_section(comp: &mut CompositionPayload, sec: &AlgorithmSection) {
    let algo = sec.statements.to_vec();
    let keyword = sec
        .initial_keyword
        .clone()
        .unwrap_or(sec.algorithm_keyword.clone());
    if sec.initial {
        comp.initial_algorithms.push(algo);
        if comp.initial_algorithm_keyword.is_none() {
            comp.initial_algorithm_keyword = Some(keyword);
        }
        return;
    }
    comp.algorithms.push(algo);
    if comp.algorithm_keyword.is_none() {
        comp.algorithm_keyword = Some(sec.algorithm_keyword.clone());
    }
}

/// Validate annotation modifiers per MLS §18.2.
pub(crate) fn validate_annotation_modifiers(
    arg_list: &ExpressionList,
    annotation_token: &rumoca_core::Token,
) -> Result<(), anyhow::Error> {
    for each in &arg_list.each_flags {
        if *each {
            return Err(semantic_error_from_token(
                "MLS §18.2: 'each' modifier is not allowed in annotations",
                annotation_token,
            ));
        }
    }
    for is_final in &arg_list.final_flags {
        if *is_final {
            return Err(semantic_error_from_token(
                "MLS §18.2: 'final' modifier is not allowed in annotations",
                annotation_token,
            ));
        }
    }
    for redeclare in &arg_list.redeclare_flags {
        if *redeclare {
            return Err(semantic_error_from_token(
                "MLS §18.2: redeclare is not allowed in annotations",
                annotation_token,
            ));
        }
    }
    for replaceable in &arg_list.replaceable_flags {
        if *replaceable {
            return Err(semantic_error_from_token(
                "MLS §18.2: replaceable is not allowed in annotations",
                annotation_token,
            ));
        }
    }
    Ok(())
}

impl TryFrom<&modelica_grammar_trait::StoredDefinition> for rumoca_ir_ast::StoredDefinition {
    type Error = anyhow::Error;

    fn try_from(
        ast: &modelica_grammar_trait::StoredDefinition,
    ) -> std::result::Result<Self, Self::Error> {
        let mut def = rumoca_ir_ast::StoredDefinition {
            classes: IndexMap::default(),
            ..Default::default()
        };

        for class in &ast.stored_definition_list {
            let class_name = &class.class_definition.name.text;

            if def.classes.contains_key(class_name.as_ref()) {
                return Err(semantic_error_from_token(
                    format!("Duplicate top-level class definition '{class_name}'"),
                    &class.class_definition.name,
                ));
            }

            let mut definition = (*class.class_definition).clone();
            if let Some(prefix) = &class.stored_definition_opt0 {
                definition.is_final = true;
                cover_location(&mut definition.location, &prefix.r#final.r#final.location);
            }
            cover_location(&mut definition.location, &class.semicolon.location);
            def.classes.insert(class_name.to_string(), definition);
        }
        def.within = ast.stored_definition_opt.as_ref().map(|within_clause| {
            within_clause
                .stored_definition_opt1
                .as_ref()
                .map(|w| w.name.clone())
                .unwrap_or_else(|| rumoca_ir_ast::Name {
                    resolved_path: Vec::new(),
                    absolute: false,
                    name: vec![],
                    def_id: None,
                })
        });
        Ok(def)
    }
}

/// MLS §2.3.3 restricts declarations, not uses of predefined types.
pub(crate) fn validate_declared_name(name: &rumoca_core::Token) -> anyhow::Result<()> {
    if rumoca_core::is_predefined_user_redeclaration(&name.text) {
        return Err(semantic_error_from_token(
            format!("Cannot redeclare predefined type '{}'", name.text),
            name,
        ));
    }
    Ok(())
}

fn validate_enum_literals(literals: &[rumoca_ir_ast::EnumLiteral]) -> anyhow::Result<()> {
    let mut names = std::collections::HashSet::with_capacity(literals.len());
    for literal in literals {
        validate_declared_name(&literal.ident)?;
        if !names.insert(&literal.ident.text) {
            return Err(semantic_error_from_token(
                format!("Duplicate enumeration literal '{}'", literal.ident.text),
                &literal.ident,
            ));
        }
    }
    Ok(())
}

fn validate_class_restrictions(class_def: &rumoca_ir_ast::ClassDef) -> anyhow::Result<()> {
    match class_def.class_type {
        rumoca_core::ClassType::Connector => validate_connector_restrictions(class_def)?,
        rumoca_core::ClassType::Package => validate_package_restrictions(class_def)?,
        rumoca_core::ClassType::Record => validate_record_restrictions(class_def)?,
        rumoca_core::ClassType::Function => validate_function_restrictions(class_def)?,
        _ => {}
    }

    if let Some(end_name) = &class_def.end_name_token
        && end_name.text != class_def.name.text
    {
        return Err(semantic_error_from_token(
            format!(
                "End name '{}' does not match class name '{}' (line {})",
                end_name.text, class_def.name.text, end_name.location.start_line
            ),
            end_name,
        ));
    }

    Ok(())
}

fn class_restriction_error(class_def: &rumoca_ir_ast::ClassDef, message: String) -> anyhow::Error {
    semantic_error_from_token(message, &class_def.name)
}

fn validate_connector_restrictions(class_def: &rumoca_ir_ast::ClassDef) -> anyhow::Result<()> {
    if !class_def.equations.is_empty() || !class_def.initial_equations.is_empty() {
        return Err(class_restriction_error(
            class_def,
            format!(
                "Connector '{}' cannot have equation sections (line {})",
                class_def.name.text, class_def.location.start_line
            ),
        ));
    }
    if !class_def.algorithms.is_empty() || !class_def.initial_algorithms.is_empty() {
        return Err(class_restriction_error(
            class_def,
            format!(
                "Connector '{}' cannot have algorithm sections (line {})",
                class_def.name.text, class_def.location.start_line
            ),
        ));
    }
    if class_def.components.values().any(|c| c.is_protected) {
        return Err(class_restriction_error(
            class_def,
            format!(
                "Connector '{}' cannot have protected elements (line {})",
                class_def.name.text, class_def.location.start_line
            ),
        ));
    }
    Ok(())
}

fn validate_package_restrictions(class_def: &rumoca_ir_ast::ClassDef) -> anyhow::Result<()> {
    if !class_def.equations.is_empty() || !class_def.initial_equations.is_empty() {
        return Err(class_restriction_error(
            class_def,
            format!(
                "Package '{}' cannot have equation sections (line {})",
                class_def.name.text, class_def.location.start_line
            ),
        ));
    }
    if !class_def.algorithms.is_empty() || !class_def.initial_algorithms.is_empty() {
        return Err(class_restriction_error(
            class_def,
            format!(
                "Package '{}' cannot have algorithm sections (line {})",
                class_def.name.text, class_def.location.start_line
            ),
        ));
    }
    for (name, comp) in &class_def.components {
        if !matches!(comp.variability, rumoca_core::Variability::Constant(_)) {
            return Err(class_restriction_error(
                class_def,
                format!(
                    "Package '{}' can only contain constants, not '{}' (line {})",
                    class_def.name.text, name, class_def.location.start_line
                ),
            ));
        }
    }
    Ok(())
}

fn validate_record_restrictions(class_def: &rumoca_ir_ast::ClassDef) -> anyhow::Result<()> {
    if !class_def.equations.is_empty() || !class_def.initial_equations.is_empty() {
        return Err(class_restriction_error(
            class_def,
            format!(
                "Record '{}' cannot have equation sections (line {})",
                class_def.name.text, class_def.location.start_line
            ),
        ));
    }
    if !class_def.algorithms.is_empty() || !class_def.initial_algorithms.is_empty() {
        return Err(class_restriction_error(
            class_def,
            format!(
                "Record '{}' cannot have algorithm sections (line {})",
                class_def.name.text, class_def.location.start_line
            ),
        ));
    }
    Ok(())
}

fn validate_function_restrictions(class_def: &rumoca_ir_ast::ClassDef) -> anyhow::Result<()> {
    if !class_def.equations.is_empty() || !class_def.initial_equations.is_empty() {
        return Err(class_restriction_error(
            class_def,
            format!(
                "Function '{}' cannot have equation sections (line {})",
                class_def.name.text, class_def.location.start_line
            ),
        ));
    }
    if !class_def.initial_algorithms.is_empty() {
        return Err(class_restriction_error(
            class_def,
            format!(
                "Function '{}' cannot have initial algorithm sections (line {})",
                class_def.name.text, class_def.location.start_line
            ),
        ));
    }
    Ok(())
}

/// Convert grammar ClassType to IR ClassType
fn convert_class_type(class_type: &modelica_grammar_trait::ClassType) -> rumoca_core::ClassType {
    match class_type {
        modelica_grammar_trait::ClassType::Class(_) => rumoca_core::ClassType::Class,
        modelica_grammar_trait::ClassType::Model(_) => rumoca_core::ClassType::Model,
        modelica_grammar_trait::ClassType::ClassTypeOptRecord(_) => rumoca_core::ClassType::Record,
        modelica_grammar_trait::ClassType::Block(_) => rumoca_core::ClassType::Block,
        modelica_grammar_trait::ClassType::ClassTypeOpt0Connector(_) => {
            rumoca_core::ClassType::Connector
        }
        modelica_grammar_trait::ClassType::Type(_) => rumoca_core::ClassType::Type,
        modelica_grammar_trait::ClassType::Package(_) => rumoca_core::ClassType::Package,
        modelica_grammar_trait::ClassType::ClassTypeOpt1ClassTypeOpt2Function(_) => {
            rumoca_core::ClassType::Function
        }
        modelica_grammar_trait::ClassType::Operator(_) => rumoca_core::ClassType::Operator,
    }
}

/// Check if the class type is an expandable connector (MLS §9.1.3)
fn is_expandable_connector(class_type: &modelica_grammar_trait::ClassType) -> bool {
    if let modelica_grammar_trait::ClassType::ClassTypeOpt0Connector(c) = class_type {
        c.class_type_opt0.is_some()
    } else {
        false
    }
}

/// Check if the class type is an operator record (MLS §14)
fn is_operator_record(class_type: &modelica_grammar_trait::ClassType) -> bool {
    if let modelica_grammar_trait::ClassType::ClassTypeOptRecord(r) = class_type {
        r.class_type_opt.is_some()
    } else {
        false
    }
}

/// Function purity (MLS §12.3): `(pure, declared)`. Functions are pure by
/// default; `declared` records whether the source wrote `pure`/`impure`
/// explicitly (external functions without it are deprecated, FUNC-032).
fn function_purity(class_type: &modelica_grammar_trait::ClassType) -> (bool, bool) {
    if let modelica_grammar_trait::ClassType::ClassTypeOpt1ClassTypeOpt2Function(f) = class_type {
        if let Some(ref opt1) = f.class_type_opt1 {
            let pure = !matches!(
                *opt1.class_type_opt1_group,
                modelica_grammar_trait::ClassTypeOpt1Group::Impure(_)
            );
            (pure, true)
        } else {
            (true, false)
        }
    } else {
        // Non-function classes - purity is not meaningful.
        (true, false)
    }
}

/// Extract the keyword token from grammar ClassType for semantic highlighting
fn get_class_type_token(class_type: &modelica_grammar_trait::ClassType) -> rumoca_core::Token {
    match class_type {
        modelica_grammar_trait::ClassType::Class(c) => c.class.class.clone().into(),
        modelica_grammar_trait::ClassType::Model(m) => m.model.model.clone().into(),
        modelica_grammar_trait::ClassType::ClassTypeOptRecord(r) => r.record.record.clone().into(),
        modelica_grammar_trait::ClassType::Block(b) => b.block.block.clone().into(),
        modelica_grammar_trait::ClassType::ClassTypeOpt0Connector(c) => {
            c.connector.connector.clone().into()
        }
        modelica_grammar_trait::ClassType::Type(t) => t.r#type.r#type.clone().into(),
        modelica_grammar_trait::ClassType::Package(p) => p.package.package.clone().into(),
        modelica_grammar_trait::ClassType::ClassTypeOpt1ClassTypeOpt2Function(f) => {
            f.function.function.clone().into()
        }
        modelica_grammar_trait::ClassType::Operator(o) => o.operator.operator.clone().into(),
    }
}

/// Context for class conversion - common fields from ClassDefinition
struct ClassConversionContext {
    class_type: rumoca_core::ClassType,
    class_type_token: rumoca_core::Token,
    encapsulated: bool,
    partial: bool,
    expandable: bool,
    operator_record: bool,
    /// True if the function is pure (MLS §12.3). Functions are pure by default.
    pure: bool,
    /// True when `pure`/`impure` was written explicitly.
    purity_declared: bool,
}

impl ClassConversionContext {
    fn from_ast(ast: &modelica_grammar_trait::ClassDefinition) -> Self {
        Self {
            class_type: convert_class_type(&ast.class_prefixes.class_type),
            class_type_token: get_class_type_token(&ast.class_prefixes.class_type),
            encapsulated: ast.class_definition_opt.is_some(),
            partial: ast.class_prefixes.class_prefixes_opt.is_some(),
            expandable: is_expandable_connector(&ast.class_prefixes.class_type),
            operator_record: is_operator_record(&ast.class_prefixes.class_type),
            pure: function_purity(&ast.class_prefixes.class_type).0,
            purity_declared: function_purity(&ast.class_prefixes.class_type).1,
        }
    }
}

/// Convert a standard class specifier to ClassDef.
fn convert_standard_class_specifier(
    spec: &modelica_grammar_trait::StandardClassSpecifier,
    ctx: &ClassConversionContext,
) -> Result<rumoca_ir_ast::ClassDef, anyhow::Error> {
    // Move the class body out of the grammar payload instead of deep-copying
    // it at every nesting level.
    let body = spec.composition.take();
    let class_def = rumoca_ir_ast::ClassDef {
        def_id: None,
        scope_id: None,
        name: spec.name.clone(),
        class_type: ctx.class_type.clone(),
        class_type_token: ctx.class_type_token.clone(),
        description: spec.description_string.tokens.clone(),
        location: span_location(&spec.name, &spec.ident),
        extends: body.extends,
        imports: body.imports,
        classes: body.classes,
        equations: body.equations,
        algorithms: body.algorithms,
        initial_equations: body.initial_equations,
        initial_algorithms: body.initial_algorithms,
        components: body.components,
        encapsulated: ctx.encapsulated,
        partial: ctx.partial,
        expandable: ctx.expandable,
        operator_record: ctx.operator_record,
        pure: ctx.pure,
        purity_declared: ctx.purity_declared,
        causality: rumoca_core::Causality::Empty,
        equation_keyword: body.equation_keyword,
        initial_equation_keyword: body.initial_equation_keyword,
        algorithm_keyword: body.algorithm_keyword,
        initial_algorithm_keyword: body.initial_algorithm_keyword,
        end_name_token: Some(spec.ident.clone()),
        enumeration: None,
        annotation: body.annotation,
        is_protected: false,
        is_final: false,
        is_inner: false,
        is_outer: false,
        is_replaceable: false,
        is_redeclare: false,
        is_class_extends: false,
        redeclare_target_def_id: None,
        constrainedby: None,
        constraining_modifications: Vec::new(),
        array_subscripts: vec![],
        external: body.external,
        partial_derivative: None,
    };
    validate_class_restrictions(&class_def)?;
    Ok(class_def)
}

/// Convert an extends class specifier to ClassDef.
fn convert_extends_class_specifier(
    spec: &modelica_grammar_trait::ExtendsClassSpecifier,
    ctx: &ClassConversionContext,
) -> Result<rumoca_ir_ast::ClassDef, anyhow::Error> {
    let extends_modifiers = extract_extends_modifiers(&spec.extends_class_specifier_opt);
    let extends_name = rumoca_ir_ast::Name {
        resolved_path: Vec::new(),
        absolute: false,
        name: vec![spec.ident.clone()],
        def_id: None,
    };
    let inherited_extends = rumoca_ir_ast::Extend {
        base_name: extends_name,
        base_def_id: None,
        location: spec.ident.location.clone(),
        modifications: extends_modifiers,
        break_names: vec![],
        is_protected: false,
        annotation: vec![],
    };

    // Combine inherited extends with composition extends. The class body is
    // moved out of the grammar payload, not deep-copied.
    let body = spec.composition.take();
    let mut all_extends = vec![inherited_extends];
    all_extends.extend(body.extends);

    let class_def = rumoca_ir_ast::ClassDef {
        def_id: None,
        scope_id: None,
        name: spec.ident.clone(),
        class_type: ctx.class_type.clone(),
        class_type_token: ctx.class_type_token.clone(),
        description: spec.description_string.tokens.clone(),
        location: span_location(&spec.ident, &spec.ident0),
        extends: all_extends,
        imports: body.imports,
        classes: body.classes,
        equations: body.equations,
        algorithms: body.algorithms,
        initial_equations: body.initial_equations,
        initial_algorithms: body.initial_algorithms,
        components: body.components,
        encapsulated: ctx.encapsulated,
        partial: ctx.partial,
        expandable: ctx.expandable,
        operator_record: ctx.operator_record,
        pure: ctx.pure,
        purity_declared: ctx.purity_declared,
        causality: rumoca_core::Causality::Empty,
        equation_keyword: body.equation_keyword,
        initial_equation_keyword: body.initial_equation_keyword,
        algorithm_keyword: body.algorithm_keyword,
        initial_algorithm_keyword: body.initial_algorithm_keyword,
        end_name_token: Some(spec.ident0.clone()),
        enumeration: None,
        annotation: body.annotation,
        is_protected: false,
        is_final: false,
        is_inner: false,
        is_outer: false,
        is_replaceable: false,
        is_redeclare: false,
        is_class_extends: true,
        redeclare_target_def_id: None,
        constrainedby: None,
        constraining_modifications: Vec::new(),
        array_subscripts: vec![],
        external: body.external,
        partial_derivative: None,
    };
    validate_class_restrictions(&class_def)?;
    Ok(class_def)
}

/// Convert an enum class specifier to ClassDef.
fn convert_enum_class_specifier(
    enum_spec: &modelica_grammar_trait::EnumClassSpecifier,
    ctx: &ClassConversionContext,
) -> anyhow::Result<rumoca_ir_ast::ClassDef> {
    let enum_literals = extract_enum_literals(&enum_spec.enum_class_specifier_group);
    Ok(rumoca_ir_ast::ClassDef {
        def_id: None,
        scope_id: None,
        name: enum_spec.ident.clone(),
        class_type: rumoca_core::ClassType::Type,
        class_type_token: ctx.class_type_token.clone(),
        description: enum_spec.description.description_string.tokens.clone(),
        location: enum_spec.ident.location.clone(),
        extends: vec![],
        imports: vec![],
        classes: IndexMap::default(),
        equations: vec![],
        algorithms: vec![],
        initial_equations: vec![],
        initial_algorithms: vec![],
        components: IndexMap::default(),
        encapsulated: ctx.encapsulated,
        partial: ctx.partial,
        expandable: false,
        operator_record: false,
        pure: true, // Enums are not functions
        purity_declared: false,
        causality: rumoca_core::Causality::Empty,
        equation_keyword: None,
        initial_equation_keyword: None,
        algorithm_keyword: None,
        initial_algorithm_keyword: None,
        end_name_token: None,
        enumeration: Some(match &*enum_spec.enum_class_specifier_group {
            modelica_grammar_trait::EnumClassSpecifierGroup::Colon(_) => {
                rumoca_ir_ast::EnumDefinition::Wildcard
            }
            _ => rumoca_ir_ast::EnumDefinition::Explicit(enum_literals),
        }),
        annotation: crate::elements::extract_annotation(&enum_spec.description)?,
        is_protected: false,
        is_final: false,
        is_inner: false,
        is_outer: false,
        is_replaceable: false,
        is_redeclare: false,
        is_class_extends: false,
        redeclare_target_def_id: None,
        constrainedby: None,
        constraining_modifications: Vec::new(),
        array_subscripts: vec![],
        external: None, // Enums don't have external declarations
        partial_derivative: None,
    })
}

/// Convert a type class specifier to ClassDef.
fn convert_type_class_specifier(
    type_spec: &modelica_grammar_trait::TypeClassSpecifier,
    ctx: &ClassConversionContext,
) -> anyhow::Result<rumoca_ir_ast::ClassDef> {
    let base_type_name = crate::references::type_specifier_name(&type_spec.type_specifier);
    let causality = extract_causality_from_base_prefix(&type_spec.base_prefix);
    let array_subscripts = extract_type_array_subscripts(&type_spec.type_class_specifier_opt);
    let modifications = extract_type_class_mods(&type_spec.type_class_specifier_opt0);
    rumoca_ir_ast::check_extend_modifications(&modifications)
        .map_err(|error| super::elements::modification_derive_error(*error))?;

    let extend = rumoca_ir_ast::Extend {
        base_name: base_type_name,
        base_def_id: None,
        location: type_spec.ident.location.clone(),
        modifications,
        break_names: vec![],
        is_protected: false,
        annotation: vec![],
    };

    Ok(rumoca_ir_ast::ClassDef {
        def_id: None,
        scope_id: None,
        name: type_spec.ident.clone(),
        class_type: ctx.class_type.clone(),
        class_type_token: ctx.class_type_token.clone(),
        description: type_spec.description.description_string.tokens.clone(),
        location: type_spec.ident.location.clone(),
        extends: vec![extend],
        imports: vec![],
        classes: IndexMap::default(),
        equations: vec![],
        algorithms: vec![],
        initial_equations: vec![],
        initial_algorithms: vec![],
        components: IndexMap::default(),
        encapsulated: ctx.encapsulated,
        partial: ctx.partial,
        expandable: ctx.expandable,
        operator_record: ctx.operator_record,
        pure: ctx.pure,
        purity_declared: ctx.purity_declared,
        causality,
        equation_keyword: None,
        initial_equation_keyword: None,
        algorithm_keyword: None,
        initial_algorithm_keyword: None,
        end_name_token: None,
        enumeration: None,
        annotation: crate::elements::extract_annotation(&type_spec.description)?,
        is_protected: false,
        is_final: false,
        is_inner: false,
        is_outer: false,
        is_replaceable: false,
        is_redeclare: false,
        is_class_extends: false,
        redeclare_target_def_id: None,
        constrainedby: None,
        constraining_modifications: Vec::new(),
        array_subscripts,
        external: None, // Type aliases don't have external declarations
        partial_derivative: None,
    })
}

/// Convert a function partial class specifier to ClassDef.
fn convert_function_partial_class_specifier(
    partial_spec: &modelica_grammar_trait::FunctionPartialClassSpecifier,
    ctx: &ClassConversionContext,
) -> anyhow::Result<rumoca_ir_ast::ClassDef> {
    let base_func_name = partial_spec
        .function_partial_application
        .type_specifier
        .name
        .clone();

    // Extract named argument modifications and convert to ExtendModification
    let raw_mods = extract_partial_app_mods(
        &partial_spec
            .function_partial_application
            .function_partial_application_opt,
    )?;
    let modifications: Vec<rumoca_ir_ast::ExtendModification> = raw_mods
        .into_iter()
        .map(|expr| rumoca_ir_ast::ExtendModification {
            expr,
            each: false,
            final_: false,
            redeclare: false,
        })
        .collect();

    let extend = rumoca_ir_ast::Extend {
        base_name: base_func_name,
        base_def_id: None,
        location: partial_spec.ident.location.clone(),
        modifications,
        break_names: vec![],
        is_protected: false,
        annotation: vec![],
    };

    Ok(rumoca_ir_ast::ClassDef {
        def_id: None,
        scope_id: None,
        name: partial_spec.ident.clone(),
        class_type: ctx.class_type.clone(),
        class_type_token: ctx.class_type_token.clone(),
        description: partial_spec.description.description_string.tokens.clone(),
        location: partial_spec.ident.location.clone(),
        extends: vec![extend],
        imports: vec![],
        classes: IndexMap::default(),
        equations: vec![],
        algorithms: vec![],
        initial_equations: vec![],
        initial_algorithms: vec![],
        components: IndexMap::default(),
        encapsulated: ctx.encapsulated,
        partial: ctx.partial,
        expandable: false,
        operator_record: false,
        pure: ctx.pure,
        purity_declared: ctx.purity_declared,
        causality: rumoca_core::Causality::Empty,
        equation_keyword: None,
        initial_equation_keyword: None,
        algorithm_keyword: None,
        initial_algorithm_keyword: None,
        end_name_token: None,
        enumeration: None,
        annotation: crate::elements::extract_annotation(&partial_spec.description)?,
        is_protected: false,
        is_final: false,
        is_inner: false,
        is_outer: false,
        is_replaceable: false,
        is_redeclare: false,
        is_class_extends: false,
        redeclare_target_def_id: None,
        constrainedby: None,
        constraining_modifications: Vec::new(),
        array_subscripts: vec![],
        external: None, // Function partial applications don't have external declarations
        partial_derivative: None,
    })
}

/// Convert a der class specifier to ClassDef.
///
/// Modelica short form (MLS §12.7.2):
/// `function f_der = der(f, x, y);`
///
/// The class records the differentiated function and inputs as
/// [`rumoca_ir_ast::PartialDerivative`] and has no body: its meaning is the
/// partial derivative of `f`, which no inheritance relation states.
fn convert_der_class_specifier(
    der_spec: &modelica_grammar_trait::DerClassSpecifier,
    ctx: &ClassConversionContext,
) -> anyhow::Result<rumoca_ir_ast::ClassDef> {
    let inputs = std::iter::once(der_spec.ident0.clone())
        .chain(
            der_spec
                .der_class_specifier_list
                .iter()
                .map(|item| item.ident.clone()),
        )
        .collect();
    let partial_derivative = rumoca_ir_ast::PartialDerivative {
        function: crate::references::type_specifier_name(&der_spec.type_specifier),
        inputs,
    };

    Ok(rumoca_ir_ast::ClassDef {
        def_id: None,
        scope_id: None,
        name: der_spec.ident.clone(),
        class_type: ctx.class_type.clone(),
        class_type_token: ctx.class_type_token.clone(),
        description: der_spec.description.description_string.tokens.clone(),
        location: der_spec.ident.location.clone(),
        extends: vec![],
        imports: vec![],
        classes: IndexMap::default(),
        equations: vec![],
        algorithms: vec![],
        initial_equations: vec![],
        initial_algorithms: vec![],
        components: IndexMap::default(),
        encapsulated: ctx.encapsulated,
        partial: ctx.partial,
        expandable: false,
        operator_record: false,
        pure: ctx.pure,
        purity_declared: ctx.purity_declared,
        causality: rumoca_core::Causality::Empty,
        equation_keyword: None,
        initial_equation_keyword: None,
        algorithm_keyword: None,
        initial_algorithm_keyword: None,
        end_name_token: None,
        enumeration: None,
        annotation: crate::elements::extract_annotation(&der_spec.description)?,
        is_protected: false,
        is_final: false,
        is_inner: false,
        is_outer: false,
        is_replaceable: false,
        is_redeclare: false,
        is_class_extends: false,
        redeclare_target_def_id: None,
        constrainedby: None,
        constraining_modifications: Vec::new(),
        array_subscripts: vec![],
        external: None,
        partial_derivative: Some(partial_derivative),
    })
}

/// Grammar payload for `class_definition`.
///
/// Boxed so the parser stack item, which is as large as its largest grammar
/// payload, does not carry a whole `ClassDef` inline.
#[derive(Debug, Default, Clone)]
pub struct BoxedClassDef(Box<rumoca_ir_ast::ClassDef>);

impl std::ops::Deref for BoxedClassDef {
    type Target = rumoca_ir_ast::ClassDef;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl TryFrom<&modelica_grammar_trait::ClassDefinition> for BoxedClassDef {
    type Error = anyhow::Error;

    fn try_from(
        ast: &modelica_grammar_trait::ClassDefinition,
    ) -> std::result::Result<Self, Self::Error> {
        Ok(Self(Box::new(ast.try_into()?)))
    }
}

impl TryFrom<&modelica_grammar_trait::ClassDefinition> for rumoca_ir_ast::ClassDef {
    type Error = anyhow::Error;

    fn try_from(
        ast: &modelica_grammar_trait::ClassDefinition,
    ) -> std::result::Result<Self, Self::Error> {
        let ctx = ClassConversionContext::from_ast(ast);

        let mut definition = match &*ast.class_specifier {
            modelica_grammar_trait::ClassSpecifier::LongClassSpecifier(long) => {
                match &*long.long_class_specifier {
                    modelica_grammar_trait::LongClassSpecifier::StandardClassSpecifier(spec) => {
                        convert_standard_class_specifier(&spec.standard_class_specifier, &ctx)
                    }
                    modelica_grammar_trait::LongClassSpecifier::ExtendsClassSpecifier(ext) => {
                        convert_extends_class_specifier(&ext.extends_class_specifier, &ctx)
                    }
                }
            }
            modelica_grammar_trait::ClassSpecifier::DerClassSpecifier(spec) => {
                convert_der_class_specifier(&spec.der_class_specifier, &ctx)
            }
            modelica_grammar_trait::ClassSpecifier::ShortClassSpecifier(short) => {
                match &*short.short_class_specifier {
                    modelica_grammar_trait::ShortClassSpecifier::EnumClassSpecifier(spec) => {
                        convert_enum_class_specifier(&spec.enum_class_specifier, &ctx)
                    }
                    modelica_grammar_trait::ShortClassSpecifier::TypeClassSpecifier(spec) => {
                        convert_type_class_specifier(&spec.type_class_specifier, &ctx)
                    }
                    modelica_grammar_trait::ShortClassSpecifier::FunctionPartialClassSpecifier(
                        spec,
                    ) => convert_function_partial_class_specifier(
                        &spec.function_partial_class_specifier,
                        &ctx,
                    ),
                }
            }
        }?;
        validate_declared_name(&definition.name)?;
        if let Some(rumoca_ir_ast::EnumDefinition::Explicit(literals)) = &definition.enumeration {
            validate_enum_literals(literals)?;
        }
        cover_class_prefixes(&mut definition.location, ast);
        Ok(definition)
    }
}

fn cover_class_prefixes(
    location: &mut rumoca_core::Location,
    ast: &modelica_grammar_trait::ClassDefinition,
) {
    cover_location(
        location,
        &get_class_type_token(&ast.class_prefixes.class_type).location,
    );
    if let Some(prefix) = &ast.class_definition_opt {
        cover_location(location, &prefix.encapsulated.encapsulated.location);
    }
    if let Some(prefix) = &ast.class_prefixes.class_prefixes_opt {
        cover_location(location, &prefix.partial.partial.location);
    }
    match &*ast.class_prefixes.class_type {
        modelica_grammar_trait::ClassType::ClassTypeOptRecord(record) => {
            if let Some(prefix) = &record.class_type_opt {
                cover_location(location, &prefix.operator.operator.location);
            }
        }
        modelica_grammar_trait::ClassType::ClassTypeOpt0Connector(connector) => {
            if let Some(prefix) = &connector.class_type_opt0 {
                cover_location(location, &prefix.expandable.expandable.location);
            }
        }
        modelica_grammar_trait::ClassType::ClassTypeOpt1ClassTypeOpt2Function(function) => {
            if let Some(prefix) = &function.class_type_opt2 {
                cover_location(location, &prefix.operator.operator.location);
            }
            if let Some(prefix) = &function.class_type_opt1 {
                match &*prefix.class_type_opt1_group {
                    modelica_grammar_trait::ClassTypeOpt1Group::Pure(p) => {
                        cover_location(location, &p.pure.pure.location)
                    }
                    modelica_grammar_trait::ClassTypeOpt1Group::Impure(p) => {
                        cover_location(location, &p.impure.impure.location)
                    }
                }
            }
        }
        _ => {}
    }
}

#[derive(Debug, Default, Clone)]
pub(crate) struct CompositionPayload {
    pub(crate) extends: Vec<rumoca_ir_ast::Extend>,
    pub(crate) imports: Vec<rumoca_ir_ast::Import>,
    pub(crate) components: IndexMap<String, rumoca_ir_ast::Component>,
    pub(crate) classes: IndexMap<String, rumoca_ir_ast::ClassDef>,
    pub(crate) equations: Vec<rumoca_ir_ast::Equation>,
    pub(crate) initial_equations: Vec<rumoca_ir_ast::Equation>,
    pub(crate) algorithms: Vec<Vec<rumoca_ir_ast::Statement>>,
    pub(crate) initial_algorithms: Vec<Vec<rumoca_ir_ast::Statement>>,
    /// Token for "equation" keyword (if present)
    pub(crate) equation_keyword: Option<rumoca_core::Token>,
    /// Token for "initial equation" keyword (if present)
    pub(crate) initial_equation_keyword: Option<rumoca_core::Token>,
    /// Token for "algorithm" keyword (if present)
    pub(crate) algorithm_keyword: Option<rumoca_core::Token>,
    /// Token for "initial algorithm" keyword (if present)
    pub(crate) initial_algorithm_keyword: Option<rumoca_core::Token>,
    /// Annotation clause for this class
    pub(crate) annotation: Vec<rumoca_ir_ast::Expression>,
    /// External function declaration (MLS §12.9)
    pub(crate) external: Option<rumoca_ir_ast::ExternalFunction>,
}

/// Grammar payload for `composition`, consumed exactly once by the enclosing
/// class specifier conversion.
///
/// Moving the payload out through a shared reference is sound because parol
/// pops each nonterminal payload once, converts it once, and drops it; see the
/// `take_cell` module docs. The payload is boxed so the parser stack item,
/// which is as large as its largest grammar payload, stays small.
#[derive(Debug, Default, Clone)]
pub struct Composition {
    payload: TakeCell<Box<CompositionPayload>>,
}

impl Composition {
    pub(crate) fn new(payload: CompositionPayload) -> Self {
        Self {
            payload: TakeCell::new(Box::new(payload)),
        }
    }

    /// Move the class body out. Callable exactly once.
    pub(crate) fn take(&self) -> CompositionPayload {
        *self.payload.take()
    }
}

impl TryFrom<&modelica_grammar_trait::Composition> for Composition {
    type Error = anyhow::Error;

    fn try_from(
        ast: &modelica_grammar_trait::Composition,
    ) -> std::result::Result<Self, Self::Error> {
        // Move the unqualified element list in instead of copying it; the
        // grammar payload is dead as soon as this conversion returns.
        let ElementListPayload {
            components,
            classes,
            imports,
            extends,
        } = ast.element_list.take();
        let mut comp = CompositionPayload {
            components,
            classes,
            imports,
            extends,
            ..Default::default()
        };

        for comp_list in &ast.composition_list {
            merge_composition_list_group(&mut comp, &comp_list.composition_list_group)?;
        }

        if let Some(annotation_opt) = &ast.composition_opt0
            && let Some(class_mod_opt) = &annotation_opt
                .annotation_clause
                .class_modification
                .class_modification_opt
        {
            validate_annotation_modifiers(
                &class_mod_opt.argument_list,
                &annotation_opt.annotation_clause.annotation.annotation,
            )?;
            comp.annotation = class_mod_opt.argument_list.args.clone();
        }

        // Extract external function declaration (MLS §12.9)
        if let Some(external_opt) = &ast.composition_opt {
            comp.external = Some(extract_external_function(external_opt)?);
        }

        Ok(Composition::new(comp))
    }
}

/// Merge one `public`/`protected`/`equation`/`algorithm` section into `comp`.
fn merge_composition_list_group(
    comp: &mut CompositionPayload,
    group: &modelica_grammar_trait::CompositionListGroup,
) -> Result<(), anyhow::Error> {
    match group {
        modelica_grammar_trait::CompositionListGroup::PublicElementList(elem_list) => {
            merge_element_section(comp, elem_list.element_list.take(), false)?;
        }
        modelica_grammar_trait::CompositionListGroup::ProtectedElementList(elem_list) => {
            merge_element_section(comp, elem_list.element_list.take(), true)?;
        }
        modelica_grammar_trait::CompositionListGroup::EquationSection(eq_sec) => {
            process_equation_section(comp, &eq_sec.equation_section);
        }
        modelica_grammar_trait::CompositionListGroup::AlgorithmSection(alg_sec) => {
            process_algorithm_section(comp, &alg_sec.algorithm_section);
        }
    }
    Ok(())
}

/// Merge one visibility section's elements into the composition payload.
fn merge_element_section(
    comp: &mut CompositionPayload,
    section: ElementListPayload,
    is_protected: bool,
) -> Result<(), anyhow::Error> {
    let ElementListPayload {
        components,
        classes,
        imports,
        extends,
    } = section;
    merge_components(&mut comp.components, components, is_protected)?;
    if is_protected {
        merge_classes(&mut comp.classes, classes, true);
    } else {
        comp.classes.extend(classes);
    }
    merge_extends(&mut comp.extends, extends, is_protected);
    comp.imports.extend(imports);
    Ok(())
}

/// Extract external function information from the composition.
fn extract_external_function(
    external_opt: &modelica_grammar_trait::CompositionOpt,
) -> Result<rumoca_ir_ast::ExternalFunction, anyhow::Error> {
    let mut external = rumoca_ir_ast::ExternalFunction::default();

    // Extract language specification (e.g., "C")
    if let Some(lang_spec) = &external_opt.composition_opt1 {
        // The language_specification is a string token
        external.language = Some(
            lang_spec
                .language_specification
                .string
                .text
                .trim_matches('"')
                .to_string(),
        );
    }

    // Extract external function call (name and arguments)
    if let Some(func_call) = &external_opt.composition_opt2 {
        let ext_call = &func_call.external_function_call;

        external.function_name = Some(ext_call.ident.clone());

        // Get the output assignment (if any): result = external_func(...)
        if let Some(output_opt) = &ext_call.external_function_call_opt {
            external.output = Some(output_opt.component_reference.clone());
        }

        // Get the arguments - first expression + additional expressions from list
        if let Some(args_opt) = &ext_call.external_function_call_opt0 {
            let expr_list = &args_opt.expression_list;
            let mut args = vec![(*expr_list.expression).clone()];
            for item in &expr_list.expression_list_list {
                args.push((*item.expression).clone());
            }
            external.args = args;
        }
    }

    // The annotation before the external-clause semicolon belongs to the
    // external function interface (MLS §12.9.4), not to the containing class.
    if let Some(annotation_opt) = &external_opt.composition_opt3
        && let Some(class_mod_opt) = &annotation_opt
            .annotation_clause
            .class_modification
            .class_modification_opt
    {
        validate_annotation_modifiers(
            &class_mod_opt.argument_list,
            &annotation_opt.annotation_clause.annotation.annotation,
        )?;
        external.annotation = class_mod_opt.argument_list.args.clone();
    }

    Ok(external)
}

#[derive(Debug, Default, Clone)]
pub(crate) struct ElementListPayload {
    pub(crate) components: IndexMap<String, rumoca_ir_ast::Component>,
    pub(crate) classes: IndexMap<String, rumoca_ir_ast::ClassDef>,
    pub(crate) imports: Vec<rumoca_ir_ast::Import>,
    pub(crate) extends: Vec<rumoca_ir_ast::Extend>,
}

/// Grammar payload for `element_list`, consumed exactly once by `Composition`.
///
/// Moving the payload out through a shared reference is sound because parol
/// pops each nonterminal payload once, converts it once, and drops it; see the
/// `take_cell` module docs.
#[derive(Debug, Default, Clone)]
pub struct ElementList {
    payload: TakeCell<ElementListPayload>,
}

impl ElementList {
    pub(crate) fn new(payload: ElementListPayload) -> Self {
        Self {
            payload: TakeCell::new(payload),
        }
    }

    /// Move the collected elements out. Callable exactly once.
    pub(crate) fn take(&self) -> ElementListPayload {
        self.payload.take()
    }
}
