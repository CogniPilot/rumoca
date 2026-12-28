//! Conversion for expressions.

use super::helpers::{
    collect_array_elements, convert_for_indices, expression_list_span, loc_info, merge_spans,
    required_expression_list_span, token_span,
};
use crate::errors::{semantic_error_from_expression, semantic_error_from_token};
use crate::generated::modelica_grammar_trait;
use crate::take_cell::TakeCell;
use rumoca_core::Span;
use std::collections::VecDeque;
use std::sync::Arc;

/// Grammar payload for the expression nonterminals.
///
/// Boxed so the parser stack item, which is as large as its largest grammar
/// payload, does not carry whole `Expression` values inline.
#[derive(Clone, PartialEq)]
pub struct BoxedExpression(Box<rumoca_ir_ast::Expression>);

impl std::ops::Deref for BoxedExpression {
    type Target = rumoca_ir_ast::Expression;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl std::fmt::Debug for BoxedExpression {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.0.fmt(f)
    }
}

macro_rules! boxed_expression_payload {
    ($($nonterminal:ident),* $(,)?) => {$(
        impl TryFrom<&modelica_grammar_trait::$nonterminal> for BoxedExpression {
            type Error = anyhow::Error;

            fn try_from(
                ast: &modelica_grammar_trait::$nonterminal,
            ) -> std::result::Result<Self, Self::Error> {
                Ok(Self(Box::new(ast.try_into()?)))
            }
        }
    )*};
}

boxed_expression_payload!(FunctionArgument, Expression,);

/// The precedence grammar moves a completed operand through intermediate
/// productions until a parent actually introduces an operator.
#[derive(Clone, Debug)]
pub struct PrecedenceExpression(TakeCell<Box<rumoca_ir_ast::Expression>>);

impl PrecedenceExpression {
    fn new(expression: rumoca_ir_ast::Expression) -> Self {
        Self(TakeCell::new(Box::new(expression)))
    }

    fn take(&self) -> Box<rumoca_ir_ast::Expression> {
        self.0.take()
    }
}

impl TryFrom<&modelica_grammar_trait::Primary> for PrecedenceExpression {
    type Error = anyhow::Error;

    fn try_from(ast: &modelica_grammar_trait::Primary) -> anyhow::Result<Self> {
        match ast {
            modelica_grammar_trait::Primary::ComponentPrimary(comp) => {
                Ok(Self(TakeCell::new(comp.component_primary.take())))
            }
            _ => Ok(Self::new(ast.try_into()?)),
        }
    }
}

fn infix(
    op: rumoca_core::OpBinary,
    lhs: Box<rumoca_ir_ast::Expression>,
    rhs: Box<rumoca_ir_ast::Expression>,
) -> Box<rumoca_ir_ast::Expression> {
    Box::new(rumoca_ir_ast::Expression::Binary {
        op,
        span: binary_span(&lhs, &rhs),
        lhs: Arc::from(lhs),
        rhs: Arc::from(rhs),
    })
}

fn empty_expr(span: Span) -> rumoca_ir_ast::Expression {
    rumoca_ir_ast::Expression::Empty { span }
}

fn call_span(comp: &rumoca_ir_ast::ComponentReference, args: &[rumoca_ir_ast::Expression]) -> Span {
    args.last()
        .map_or(comp.span, |last| merge_spans(comp.span, last.span()))
}

fn parsed_call_span(
    comp: &rumoca_ir_ast::ComponentReference,
    args: &FunctionCallArguments,
) -> Span {
    merge_spans(comp.span, args.delimiter_span)
}

fn binary_span(lhs: &rumoca_ir_ast::Expression, rhs: &rumoca_ir_ast::Expression) -> Span {
    merge_spans(lhs.span(), rhs.span())
}

fn class_modification_span(
    target_span: Span,
    class_modification: &modelica_grammar_trait::ClassModification,
    args: &[rumoca_ir_ast::Expression],
) -> anyhow::Result<Span> {
    let mod_span = match expression_list_span(args) {
        Some(span) => span,
        None => merge_spans(
            token_span(&class_modification.l_paren)?,
            token_span(&class_modification.r_paren)?,
        ),
    };
    Ok(merge_spans(target_span, mod_span))
}

/// Create an ExpressionList from args with default flags.
fn make_expr_list(args: Vec<rumoca_ir_ast::Expression>) -> ExpressionList {
    let len = args.len();
    ExpressionList {
        args,
        each_flags: vec![false; len],
        final_flags: vec![false; len],
        redeclare_flags: vec![false; len],
        replaceable_flags: vec![false; len],
    }
}

/// Process function arguments that have a for-comprehension.
fn process_for_comprehension(
    base_expr: &rumoca_ir_ast::Expression,
    for_clause: &modelica_grammar_trait::FunctionArgumentsOptGroupForForIndices,
) -> anyhow::Result<ExpressionList> {
    let indices = convert_for_indices(&for_clause.for_indices)?;
    let comprehension = rumoca_ir_ast::Expression::ArrayComprehension {
        span: base_expr.span(),
        expr: Arc::new(base_expr.clone()),
        indices,
        filter: None,
    };
    Ok(make_expr_list(vec![comprehension]))
}

/// Extend args from function arguments non-first group.
fn extend_from_non_first(
    args: &mut Vec<rumoca_ir_ast::Expression>,
    group: &modelica_grammar_trait::FunctionArgumentsOptGroup,
) {
    if let modelica_grammar_trait::FunctionArgumentsOptGroup::CommaFunctionArgumentsNonFirst(expr) =
        group
    {
        args.extend(expr.function_arguments_non_first.take());
    }
}

/// Extract for-indices from function arguments if present.
fn extract_for_indices(
    opt: &Option<modelica_grammar_trait::FunctionArgumentsOpt>,
) -> Option<&modelica_grammar_trait::FunctionArgumentsOptGroupForForIndices> {
    opt.as_ref()
        .and_then(|o| match &*o.function_arguments_opt_group {
            modelica_grammar_trait::FunctionArgumentsOptGroup::ForForIndices(f) => Some(f),
            _ => None,
        })
}

/// Convert expression function arguments to ExpressionList.
fn convert_expression_function_args(
    def: &modelica_grammar_trait::FunctionArgumentsExpressionFunctionArgumentsOpt,
) -> anyhow::Result<ExpressionList> {
    if let Some(for_clause) = extract_for_indices(&def.function_arguments_opt) {
        return process_for_comprehension(&def.expression, for_clause);
    }

    // Regular function arguments
    let mut args = vec![(*def.expression).clone()];
    if let Some(opt) = &def.function_arguments_opt {
        extend_from_non_first(&mut args, &opt.function_arguments_opt_group);
    }
    Ok(make_expr_list(args))
}

/// Convert a MulOperator to OpBinary.
fn mul_op_to_binary(op: &modelica_grammar_trait::MulOperator) -> rumoca_core::OpBinary {
    match op {
        modelica_grammar_trait::MulOperator::Star(_) => rumoca_core::OpBinary::Mul,
        modelica_grammar_trait::MulOperator::Slash(_) => rumoca_core::OpBinary::Div,
        modelica_grammar_trait::MulOperator::DotSlash(_) => rumoca_core::OpBinary::DivElem,
        modelica_grammar_trait::MulOperator::DotStar(_) => rumoca_core::OpBinary::MulElem,
    }
}

/// Convert an AddOperator to OpBinary.
fn add_op_to_binary(op: &modelica_grammar_trait::AddOperator) -> rumoca_core::OpBinary {
    match op {
        modelica_grammar_trait::AddOperator::Plus(_) => rumoca_core::OpBinary::Add,
        modelica_grammar_trait::AddOperator::Minus(_) => rumoca_core::OpBinary::Sub,
        modelica_grammar_trait::AddOperator::DotPlus(_) => rumoca_core::OpBinary::AddElem,
        modelica_grammar_trait::AddOperator::DotMinus(_) => rumoca_core::OpBinary::SubElem,
    }
}

/// Convert an AddOperator to OpUnary.
fn add_op_to_unary(op: &modelica_grammar_trait::AddOperator) -> rumoca_core::OpUnary {
    match op {
        modelica_grammar_trait::AddOperator::Minus(_) => rumoca_core::OpUnary::Minus,
        modelica_grammar_trait::AddOperator::Plus(_) => rumoca_core::OpUnary::Plus,
        modelica_grammar_trait::AddOperator::DotMinus(_) => rumoca_core::OpUnary::DotMinus,
        modelica_grammar_trait::AddOperator::DotPlus(_) => rumoca_core::OpUnary::DotPlus,
    }
}

fn add_op_span(op: &modelica_grammar_trait::AddOperator) -> anyhow::Result<Span> {
    match op {
        modelica_grammar_trait::AddOperator::Minus(op) => token_span(&op.minus.clone().into()),
        modelica_grammar_trait::AddOperator::Plus(op) => token_span(&op.plus.clone().into()),
        modelica_grammar_trait::AddOperator::DotMinus(op) => {
            token_span(&op.dot_minus.clone().into())
        }
        modelica_grammar_trait::AddOperator::DotPlus(op) => token_span(&op.dot_plus.clone().into()),
    }
}

#[derive(Debug, Clone)]
pub struct ArraySubscripts {
    pub subscripts: Vec<rumoca_ir_ast::Subscript>,
    pub delimiter_span: Span,
}

impl TryFrom<&modelica_grammar_trait::ArraySubscripts> for ArraySubscripts {
    type Error = anyhow::Error;

    fn try_from(
        ast: &modelica_grammar_trait::ArraySubscripts,
    ) -> std::result::Result<Self, Self::Error> {
        let mut subscripts = Vec::with_capacity(1 + ast.array_subscripts_list.len());
        subscripts.push(*ast.subscript.0.take());
        for subscript in &ast.array_subscripts_list {
            subscripts.push(*subscript.subscript.0.take());
        }
        Ok(ArraySubscripts {
            subscripts,
            delimiter_span: merge_spans(token_span(&ast.l_bracket)?, token_span(&ast.r_bracket)?),
        })
    }
}

/// Keep array-index expressions off the inline parser stack.
#[derive(Clone, Debug)]
pub struct BoxedSubscript(TakeCell<Box<rumoca_ir_ast::Subscript>>);

impl TryFrom<&modelica_grammar_trait::Subscript> for BoxedSubscript {
    type Error = anyhow::Error;

    fn try_from(ast: &modelica_grammar_trait::Subscript) -> std::result::Result<Self, Self::Error> {
        let subscript = match ast {
            modelica_grammar_trait::Subscript::Colon(tok) => rumoca_ir_ast::Subscript::Range {
                token: (&tok.colon).into(),
            },
            modelica_grammar_trait::Subscript::Expression(expr) => {
                rumoca_ir_ast::Subscript::Expression((*expr.expression).clone())
            }
        };
        Ok(Self(TakeCell::new(Box::new(subscript))))
    }
}

#[derive(Debug, Clone)]
pub struct ModificationArg {
    pub expression: rumoca_ir_ast::Expression,
    /// True if this argument has `each` prefix (for array modifications)
    pub each: bool,
    /// True if this argument has `final` prefix
    pub r#final: bool,
    /// True if this argument is a redeclaration (MLS §7.3)
    pub redeclare: bool,
    /// True if this argument is an element replaceable declaration (MLS §7.3)
    pub replaceable: bool,
}

#[derive(Debug, Default, Clone)]

pub struct ExpressionList {
    pub args: Vec<rumoca_ir_ast::Expression>,
    /// Parallel to args - true if the corresponding arg has `each` modifier prefix
    pub each_flags: Vec<bool>,
    /// Parallel to args - true if the corresponding arg has `final` modifier prefix
    pub final_flags: Vec<bool>,
    /// Parallel to args - true if the corresponding arg is a redeclaration
    pub redeclare_flags: Vec<bool>,
    /// Parallel to args - true if the corresponding arg is an element replaceable declaration
    pub replaceable_flags: Vec<bool>,
}

impl ExpressionList {
    pub(crate) fn is_redeclaration(&self, index: usize) -> bool {
        self.redeclare_flags.get(index).copied().unwrap_or(false)
            || self.replaceable_flags.get(index).copied().unwrap_or(false)
    }
}

#[derive(Debug, Clone)]
pub struct FunctionCallArguments {
    pub args: Vec<rumoca_ir_ast::Expression>,
    pub each_flags: Vec<bool>,
    pub final_flags: Vec<bool>,
    pub redeclare_flags: Vec<bool>,
    pub replaceable_flags: Vec<bool>,
    pub delimiter_span: Span,
}

/// Convert a NamedArgument to a NamedArgument expression
/// This preserves the parameter name token with source location for better error messages.
fn named_argument_to_expr(
    named_arg: &modelica_grammar_trait::NamedArgument,
) -> anyhow::Result<rumoca_ir_ast::Expression> {
    // Create a NamedArgument expression that preserves the parameter name token
    Ok(rumoca_ir_ast::Expression::NamedArgument {
        span: token_span(&named_arg.ident)?,
        name: named_arg.ident.clone(),
        value: Arc::new((*named_arg.function_argument).clone()),
    })
}

/// Collect all named arguments from a NamedArguments structure
fn collect_named_arguments(
    named_args: &modelica_grammar_trait::NamedArguments,
) -> anyhow::Result<Vec<rumoca_ir_ast::Expression>> {
    let mut args = vec![named_argument_to_expr(&named_args.named_argument)?];

    // Recursively collect additional named arguments
    let mut current_opt = &named_args.named_arguments_opt;
    while let Some(opt) = current_opt {
        args.push(named_argument_to_expr(&opt.named_arguments.named_argument)?);
        current_opt = &opt.named_arguments.named_arguments_opt;
    }

    Ok(args)
}

impl TryFrom<&modelica_grammar_trait::FunctionArgument> for rumoca_ir_ast::Expression {
    type Error = anyhow::Error;

    fn try_from(
        ast: &modelica_grammar_trait::FunctionArgument,
    ) -> std::result::Result<Self, Self::Error> {
        match &ast {
            modelica_grammar_trait::FunctionArgument::Expression(expr) => {
                Ok((*expr.expression).clone())
            }
            modelica_grammar_trait::FunctionArgument::FunctionPartialApplication(fpa) => {
                // Convert 'function Foo.Bar(arg=val)' to a function call expression
                let partial_app = &fpa.function_partial_application;

                let comp = ast_name_to_comp_ref_with_local(
                    &partial_app.type_specifier.name,
                    partial_app.type_specifier.type_specifier_opt.is_some(),
                    "function partial application",
                )?;

                // Get named arguments if present
                let args = if let Some(opt) = &partial_app.function_partial_application_opt {
                    collect_named_arguments(&opt.named_arguments)?
                } else {
                    vec![]
                };

                let span = call_span(&comp, &args);
                Ok(rumoca_ir_ast::Expression::FunctionCall {
                    comp,
                    args,
                    is_partial_application: true,
                    span,
                })
            }
        }
    }
}

impl TryFrom<&modelica_grammar_trait::FunctionArguments> for ExpressionList {
    type Error = anyhow::Error;

    fn try_from(
        ast: &modelica_grammar_trait::FunctionArguments,
    ) -> std::result::Result<Self, Self::Error> {
        match &ast {
            modelica_grammar_trait::FunctionArguments::ExpressionFunctionArgumentsOpt(def) => {
                convert_expression_function_args(def)
            }
            modelica_grammar_trait::FunctionArguments::FunctionPartialApplicationFunctionArgumentsOpt0(fpa) => {
                // Convert 'function Foo.Bar(arg=val)' to a function call expression
                let partial_app = &fpa.function_partial_application;

                let comp = ast_name_to_comp_ref_with_local(
                    &partial_app.type_specifier.name,
                    partial_app.type_specifier.type_specifier_opt.is_some(),
                    "function partial application",
                )?;

                // Get named arguments if present
                let func_args = if let Some(opt) = &partial_app.function_partial_application_opt {
                    collect_named_arguments(&opt.named_arguments)?
                } else {
                    vec![]
                };

                let func_call_expr = rumoca_ir_ast::Expression::FunctionCall {
                    span: call_span(&comp, &func_args),
                    comp,
                    args: func_args,
                    is_partial_application: true,
                };

                let mut args = vec![func_call_expr];

                // Collect additional arguments if present
                if let Some(opt0) = &fpa.function_arguments_opt0 {
                    args.extend(opt0.function_arguments_non_first.take());
                }

                let each_flags = vec![false; args.len()];
                let final_flags = vec![false; args.len()];
                let redeclare_flags = vec![false; args.len()];
                let replaceable_flags = vec![false; args.len()];
                Ok(ExpressionList {
                    args,
                    each_flags,
                    final_flags,
                    redeclare_flags,
                    replaceable_flags,
                })
            }
            modelica_grammar_trait::FunctionArguments::NamedArguments(named) => {
                let args = collect_named_arguments(&named.named_arguments)?;
                let each_flags = vec![false; args.len()];
                let final_flags = vec![false; args.len()];
                let redeclare_flags = vec![false; args.len()];
                let replaceable_flags = vec![false; args.len()];
                Ok(ExpressionList {
                    args,
                    each_flags,
                    final_flags,
                    redeclare_flags,
                    replaceable_flags,
                })
            }
        }
    }
}

/// Grammar payload for `function_arguments_non_first`: the arguments after the
/// first one, consumed exactly once by the enclosing conversion.
///
/// The rule is right-recursive (`function_argument [ ',' function_arguments_non_first ]`),
/// so every level converts one argument plus the tail below it. Moving the tail
/// out and prepending onto a deque keeps a call with N positional arguments
/// O(N); copying the tail at each level was O(N^2). Moving out through a shared
/// reference is sound for the reason given in the `take_cell` module docs.
#[derive(Debug, Default, Clone)]
pub struct FunctionArgumentsTail {
    args: TakeCell<VecDeque<rumoca_ir_ast::Expression>>,
}

impl FunctionArgumentsTail {
    /// Move the arguments out, in source order. Callable exactly once.
    pub(crate) fn take(&self) -> VecDeque<rumoca_ir_ast::Expression> {
        self.args.take()
    }
}

impl TryFrom<&modelica_grammar_trait::FunctionArgumentsNonFirst> for FunctionArgumentsTail {
    type Error = anyhow::Error;

    fn try_from(
        ast: &modelica_grammar_trait::FunctionArgumentsNonFirst,
    ) -> std::result::Result<Self, Self::Error> {
        let args = match &ast {
            modelica_grammar_trait::FunctionArgumentsNonFirst::FunctionArgumentFunctionArgumentsNonFirstOpt(expr) => {
                let mut args = expr
                    .function_arguments_non_first_opt
                    .as_ref()
                    .map(|opt| opt.function_arguments_non_first.take())
                    .unwrap_or_default();
                args.push_front((*expr.function_argument).clone());
                args
            }
            modelica_grammar_trait::FunctionArgumentsNonFirst::NamedArguments(named) => {
                collect_named_arguments(&named.named_arguments)?.into()
            }
        };
        Ok(Self {
            args: TakeCell::new(args),
        })
    }
}

fn ast_name_to_comp_ref_with_local(
    name: &rumoca_ir_ast::Name,
    local: bool,
    context: &str,
) -> anyhow::Result<rumoca_ir_ast::ComponentReference> {
    let Some(first_ident) = name.name.first() else {
        anyhow::bail!("{context} is missing its leading identifier token");
    };
    let parts: Vec<rumoca_ir_ast::ComponentRefPart> = name
        .name
        .iter()
        .map(|token| rumoca_ir_ast::ComponentRefPart {
            ident: token.clone(),
            subs: None,
            def_id: None,
        })
        .collect();
    Ok(rumoca_ir_ast::ComponentReference {
        local,
        span: token_span(first_ident)?,
        parts,
        qualified_display_name: None,
    })
}

/// Build a ComponentReference from an AST Name (already converted).
/// AST Name has: name: Vec<Token> - a flat list of identifier tokens.
fn ast_name_to_comp_ref(
    name: &rumoca_ir_ast::Name,
    context: &str,
) -> anyhow::Result<rumoca_ir_ast::ComponentReference> {
    ast_name_to_comp_ref_with_local(name, false, context)
}

/// Build the redeclared component's name reference, keeping the array
/// dimensions the redeclaration states.
///
/// MLS §A.2.5 gives an `element-redeclaration` a full `component-clause1`, whose
/// `declaration` is `IDENT [ array-subscripts ] [ modification ]`. So
/// `redeclare C a[2]` restates the component's dimensions just as its original
/// declaration did, and those subscripts are the redeclaration's statement about
/// the component's shape (MLS §7.3). Dropping them here silently reshapes the
/// component to whatever the *replaced* declaration said, which is how a
/// dimension-raising redeclaration used to reach typecheck as a rank-zero
/// component and be rejected against its own subscripts.
///
/// The subscripts ride on the redeclared name's own `ComponentRefPart`, which is
/// what [`rumoca_ir_ast::ComponentRefPart::subs`] is for: it keeps them attached
/// to the name they dimension and leaves the redeclared *type* reference
/// untouched. A redeclaration that states no subscripts leaves `subs` `None`, so
/// this is a strict addition — for every source that never dimensions a
/// redeclaration (all of MSL 4.1.0) the produced AST is unchanged.
fn redeclared_name_ref(
    decl: &modelica_grammar_trait::Declaration,
) -> anyhow::Result<rumoca_ir_ast::ComponentReference> {
    let mut name_ref = ident_to_comp_ref(&decl.ident)?;
    if let Some(decl_opt) = &decl.declaration_opt
        && let Some(part) = name_ref.parts.first_mut()
    {
        part.subs = Some(decl_opt.array_subscripts.subscripts.clone());
    }
    Ok(name_ref)
}

/// Build a single-part ComponentReference from an identifier token.
fn ident_to_comp_ref(
    ident: &rumoca_core::Token,
) -> anyhow::Result<rumoca_ir_ast::ComponentReference> {
    Ok(rumoca_ir_ast::ComponentReference {
        local: false,
        span: token_span(ident)?,
        parts: vec![rumoca_ir_ast::ComponentRefPart {
            ident: ident.clone(),
            subs: None,
            def_id: None,
        }],
        qualified_display_name: None,
    })
}

fn extract_class_mod_arg_list(
    class_mod: &modelica_grammar_trait::ClassModification,
) -> ExpressionList {
    let mut arguments = class_mod
        .class_modification_opt
        .as_ref()
        .map(|opt| opt.argument_list.clone())
        .unwrap_or_default();
    arguments.redeclare_flags = (0..arguments.args.len())
        .map(|index| {
            arguments
                .redeclare_flags
                .get(index)
                .copied()
                .unwrap_or(false)
                || arguments
                    .replaceable_flags
                    .get(index)
                    .copied()
                    .unwrap_or(false)
        })
        .collect();
    arguments
}

/// Convert a TypeClassSpecifier (inner type) to a Modification expression.
fn convert_type_class_specifier_inner(
    tcs: &modelica_grammar_trait::TypeClassSpecifier,
) -> Result<rumoca_ir_ast::Expression, anyhow::Error> {
    let name_ref = ident_to_comp_ref(&tcs.ident)?;
    let new_type_ref = ast_name_to_comp_ref(&tcs.type_specifier.name, "type class specifier")?;
    let arg_list = tcs
        .type_class_specifier_opt0
        .as_ref()
        .map(|class_mod| extract_class_mod_arg_list(&class_mod.class_modification))
        .unwrap_or_default();

    let class_mod = rumoca_ir_ast::Expression::ClassModification {
        span: new_type_ref.span,
        target: new_type_ref,
        modifications: arg_list.args,
        each_flags: arg_list.each_flags,
        final_flags: arg_list.final_flags,
        redeclare_flags: arg_list.redeclare_flags,
        binding: None,
    };
    Ok(rumoca_ir_ast::Expression::Modification {
        span: merge_spans(name_ref.span, class_mod.span()),
        target: name_ref,
        value: Arc::new(class_mod),
    })
}

/// Convert an EnumClassSpecifier (inner type) to a FunctionCall expression.
fn convert_enum_class_specifier_inner(
    ecs: &modelica_grammar_trait::EnumClassSpecifier,
) -> anyhow::Result<rumoca_ir_ast::Expression> {
    let name_ref = ident_to_comp_ref(&ecs.ident)?;
    Ok(rumoca_ir_ast::Expression::FunctionCall {
        span: name_ref.span,
        comp: name_ref,
        args: vec![],
        is_partial_application: false,
    })
}

/// Collect named arguments from a NamedArguments structure recursively.
fn collect_partial_app_args(
    named_args: &modelica_grammar_trait::NamedArguments,
) -> anyhow::Result<Vec<rumoca_ir_ast::Expression>> {
    let mut args = vec![rumoca_ir_ast::Expression::NamedArgument {
        span: token_span(&named_args.named_argument.ident)?,
        name: named_args.named_argument.ident.clone(),
        value: Arc::new((*named_args.named_argument.function_argument).clone()),
    }];
    if let Some(opt) = &named_args.named_arguments_opt {
        args.extend(collect_partial_app_args(&opt.named_arguments)?);
    }
    Ok(args)
}

/// Convert a FunctionPartialClassSpecifier (inner type) to a Modification expression.
fn convert_function_partial_specifier_inner(
    fpcs: &modelica_grammar_trait::FunctionPartialClassSpecifier,
) -> Result<rumoca_ir_ast::Expression, anyhow::Error> {
    let name_ref = ident_to_comp_ref(&fpcs.ident)?;
    let base_func_ref = ast_name_to_comp_ref(
        &fpcs.function_partial_application.type_specifier.name,
        "function partial class specifier",
    )?;

    let args = match &fpcs
        .function_partial_application
        .function_partial_application_opt
    {
        Some(args_opt) => collect_partial_app_args(&args_opt.named_arguments)?,
        None => Vec::new(),
    };

    let function_call = rumoca_ir_ast::Expression::FunctionCall {
        span: call_span(&base_func_ref, &args),
        comp: base_func_ref,
        args,
        is_partial_application: true,
    };
    Ok(rumoca_ir_ast::Expression::Modification {
        span: merge_spans(name_ref.span, function_call.span()),
        target: name_ref,
        value: Arc::new(function_call),
    })
}

/// Extract modification arguments from a component declaration.
fn extract_component_mod_args(
    decl: &modelica_grammar_trait::Declaration,
) -> (ExpressionList, Option<rumoca_ir_ast::Expression>) {
    if let Some(modif) = &decl.declaration_opt0 {
        match &*modif.modification {
            modelica_grammar_trait::Modification::EquModificationExpression(eq_mod) => {
                match &*eq_mod.modification_expression {
                    modelica_grammar_trait::ModificationExpression::Expression(expr) => {
                        (ExpressionList::default(), Some((*expr.expression).clone()))
                    }
                    modelica_grammar_trait::ModificationExpression::Break(_) => {
                        (ExpressionList::default(), None)
                    }
                }
            }
            modelica_grammar_trait::Modification::ClassModificationModificationOpt(class_mod) => (
                extract_class_mod_arg_list(&class_mod.class_modification),
                class_mod.modification_opt.as_ref().and_then(|value| {
                    match &*value.modification_expression {
                        modelica_grammar_trait::ModificationExpression::Expression(expr) => {
                            Some((*expr.expression).clone())
                        }
                        modelica_grammar_trait::ModificationExpression::Break(_) => None,
                    }
                }),
            ),
        }
    } else {
        (ExpressionList::default(), None)
    }
}

/// Convert a ComponentClause1 (inner type) redeclaration to a Modification expression.
fn convert_component_clause_redecl_inner(
    cc1: &modelica_grammar_trait::ComponentClause1,
) -> Result<rumoca_ir_ast::Expression, anyhow::Error> {
    let decl = &cc1.component_declaration1.declaration;

    // Check if trying to redeclare a builtin attribute
    let redecl_name = &decl.ident.text;
    const ALL_BUILTIN_ATTRS: &[&str] = &[
        "start",
        "fixed",
        "min",
        "max",
        "nominal",
        "unit",
        "displayUnit",
        "quantity",
        "stateSelect",
        "unbounded",
    ];
    if ALL_BUILTIN_ATTRS.contains(&&**redecl_name) {
        return Err(semantic_error_from_token(
            format!(
                "Invalid redeclaration of {}, attributes of basic types may not be redeclared{}",
                redecl_name,
                loc_info(&decl.ident)
            ),
            &decl.ident,
        ));
    }

    let name_ref = redeclared_name_ref(decl)?;
    let new_type_ref =
        ast_name_to_comp_ref(&cc1.type_specifier.name, "component clause redeclaration")?;

    let (args, direct_value) = extract_component_mod_args(decl);

    // The new declaration's value, with its arguments beside it:
    // `redeclare parameter Real p(start = 2) = 5` keeps both.
    if let Some(value) = direct_value {
        let class_mod = rumoca_ir_ast::Expression::ClassModification {
            span: merge_spans(new_type_ref.span, value.span()),
            target: new_type_ref,
            modifications: args.args,
            each_flags: args.each_flags,
            final_flags: args.final_flags,
            redeclare_flags: args.redeclare_flags,
            binding: Some(Arc::new(value)),
        };
        return Ok(rumoca_ir_ast::Expression::Modification {
            span: merge_spans(name_ref.span, class_mod.span()),
            target: name_ref,
            value: Arc::new(class_mod),
        });
    }

    let span = match expression_list_span(&args.args) {
        Some(args_span) => merge_spans(new_type_ref.span, args_span),
        None => new_type_ref.span,
    };
    let class_mod = rumoca_ir_ast::Expression::ClassModification {
        span,
        target: new_type_ref,
        modifications: args.args,
        each_flags: args.each_flags,
        final_flags: args.final_flags,
        redeclare_flags: args.redeclare_flags,
        binding: None,
    };
    Ok(rumoca_ir_ast::Expression::Modification {
        span: merge_spans(name_ref.span, class_mod.span()),
        target: name_ref,
        value: Arc::new(class_mod),
    })
}

/// Convert a ShortClassSpecifier to an expression (for redeclarations).
fn convert_short_class_specifier(
    short_spec: &modelica_grammar_trait::ShortClassSpecifier,
) -> Result<rumoca_ir_ast::Expression, anyhow::Error> {
    match short_spec {
        modelica_grammar_trait::ShortClassSpecifier::TypeClassSpecifier(type_spec) => {
            // Unwrap the enum variant to get the inner TypeClassSpecifier
            convert_type_class_specifier_inner(&type_spec.type_class_specifier)
        }
        modelica_grammar_trait::ShortClassSpecifier::EnumClassSpecifier(enum_spec) => {
            // Unwrap the enum variant to get the inner EnumClassSpecifier
            convert_enum_class_specifier_inner(&enum_spec.enum_class_specifier)
        }
        modelica_grammar_trait::ShortClassSpecifier::FunctionPartialClassSpecifier(
            partial_spec,
        ) => {
            // FunctionPartialClassSpecifier is already the inner type
            convert_function_partial_specifier_inner(&partial_spec.function_partial_class_specifier)
        }
    }
}

/// Convert a replaceable component clause (inner type) to a Modification expression.
fn convert_replaceable_component_clause_inner(
    cc1: &modelica_grammar_trait::ComponentClause1,
) -> Result<rumoca_ir_ast::Expression, anyhow::Error> {
    let decl = &cc1.component_declaration1.declaration;
    let name_ref = redeclared_name_ref(decl)?;
    let new_type_ref =
        ast_name_to_comp_ref(&cc1.type_specifier.name, "replaceable component clause")?;

    if let Some(modif) = &decl.declaration_opt0 {
        match &*modif.modification {
            modelica_grammar_trait::Modification::EquModificationExpression(eq_mod) => {
                match &*eq_mod.modification_expression {
                    modelica_grammar_trait::ModificationExpression::Expression(expr) => {
                        return Ok(rumoca_ir_ast::Expression::Modification {
                            span: merge_spans(name_ref.span, expr.expression.span()),
                            target: name_ref,
                            value: Arc::new((*expr.expression).clone()),
                        });
                    }
                    modelica_grammar_trait::ModificationExpression::Break(_) => {}
                }
            }
            modelica_grammar_trait::Modification::ClassModificationModificationOpt(class_mod) => {
                let arg_list = extract_class_mod_arg_list(&class_mod.class_modification);
                let span = class_modification_span(
                    new_type_ref.span,
                    &class_mod.class_modification,
                    &arg_list.args,
                )?;
                let class_mod = rumoca_ir_ast::Expression::ClassModification {
                    span,
                    target: new_type_ref,
                    modifications: arg_list.args,
                    each_flags: arg_list.each_flags,
                    final_flags: arg_list.final_flags,
                    redeclare_flags: arg_list.redeclare_flags,
                    binding: None,
                };
                return Ok(rumoca_ir_ast::Expression::Modification {
                    span: merge_spans(name_ref.span, class_mod.span()),
                    target: name_ref,
                    value: Arc::new(class_mod),
                });
            }
        }
    }

    let class_mod = rumoca_ir_ast::Expression::ClassModification {
        span: new_type_ref.span,
        target: new_type_ref,
        modifications: vec![],
        each_flags: vec![],
        final_flags: vec![],
        redeclare_flags: vec![],
        binding: None,
    };
    Ok(rumoca_ir_ast::Expression::Modification {
        span: merge_spans(name_ref.span, class_mod.span()),
        target: name_ref,
        value: Arc::new(class_mod),
    })
}

/// Convert an ElementReplaceable redeclaration to an expression.
/// The input is the inner ElementReplaceable type directly.
fn convert_element_replaceable_redecl(
    repl: &modelica_grammar_trait::ElementReplaceable,
) -> Result<rumoca_ir_ast::Expression, anyhow::Error> {
    match &*repl.element_replaceable_group {
        modelica_grammar_trait::ElementReplaceableGroup::ShortClassDefinition(short_def) => {
            convert_short_class_specifier(&short_def.short_class_definition.short_class_specifier)
        }
        modelica_grammar_trait::ElementReplaceableGroup::ComponentClause1(comp_clause) => {
            convert_replaceable_component_clause_inner(&comp_clause.component_clause1)
        }
    }
}

/// Convert an ElementRedeclaration to an expression.
/// The input is the inner ElementRedeclaration type directly.
fn convert_element_redeclaration(
    redecl: &modelica_grammar_trait::ElementRedeclaration,
) -> Result<rumoca_ir_ast::Expression, anyhow::Error> {
    match &*redecl.element_redeclaration_group {
        modelica_grammar_trait::ElementRedeclarationGroup::ShortClassDefinition(short_def) => {
            convert_short_class_specifier(&short_def.short_class_definition.short_class_specifier)
        }
        modelica_grammar_trait::ElementRedeclarationGroup::ComponentClause1(comp_clause) => {
            convert_component_clause_redecl_inner(&comp_clause.component_clause1)
        }
        modelica_grammar_trait::ElementRedeclarationGroup::ElementReplaceable(repl) => {
            convert_element_replaceable_redecl(&repl.element_replaceable)
        }
    }
}

/// Convert an ElementModification to an expression.
/// The input is the inner ElementModification type directly.
fn convert_element_modification(
    elem: &modelica_grammar_trait::ElementModification,
    is_final: bool,
) -> Result<rumoca_ir_ast::Expression, anyhow::Error> {
    // ElementModification has: name (AST Name), element_modification_opt
    let target = ast_name_to_comp_ref(&elem.name, "element modification")?;

    match &elem.element_modification_opt {
        Some(opt) => match &*opt.modification {
            modelica_grammar_trait::Modification::ClassModificationModificationOpt(class_modif) => {
                let arg_list = extract_class_mod_arg_list(&class_modif.class_modification);
                let span = class_modification_span(
                    target.span,
                    &class_modif.class_modification,
                    &arg_list.args,
                )?;
                let mod_expr = rumoca_ir_ast::Expression::ClassModification {
                    span,
                    target: target.clone(),
                    modifications: arg_list.args,
                    each_flags: arg_list.each_flags,
                    final_flags: arg_list.final_flags,
                    redeclare_flags: arg_list.redeclare_flags,
                    binding: None,
                };

                // If there's also a value assignment (name(mods) = value), wrap in binary
                if let Some(mod_opt) = &class_modif.modification_opt {
                    match &*mod_opt.modification_expression {
                        modelica_grammar_trait::ModificationExpression::Expression(expr) => {
                            Ok(rumoca_ir_ast::Expression::Binary {
                                op: rumoca_core::OpBinary::Assign,
                                span: binary_span(&mod_expr, &expr.expression),
                                lhs: Arc::new(mod_expr),
                                rhs: Arc::new((*expr.expression).clone()),
                            })
                        }
                        modelica_grammar_trait::ModificationExpression::Break(_) => Ok(mod_expr),
                    }
                } else {
                    Ok(mod_expr)
                }
            }
            modelica_grammar_trait::Modification::EquModificationExpression(modif) => {
                match &*modif.modification_expression {
                    modelica_grammar_trait::ModificationExpression::Break(break_expr) => {
                        Ok(empty_expr(token_span(&break_expr.r#break.r#break)?))
                    }
                    modelica_grammar_trait::ModificationExpression::Expression(expr) => {
                        Ok(rumoca_ir_ast::Expression::Modification {
                            span: merge_spans(target.span, expr.expression.span()),
                            target,
                            value: Arc::new((*expr.expression).clone()),
                        })
                    }
                }
            }
        },
        // A bare final argument has a target and no binding or child modifiers.
        // Its final prefix is retained by the enclosing argument list.
        None if is_final => Ok(rumoca_ir_ast::Expression::ClassModification {
            span: target.span,
            target,
            modifications: Vec::new(),
            each_flags: Vec::new(),
            final_flags: Vec::new(),
            redeclare_flags: Vec::new(),
            binding: None,
        }),
        // An element modification without a modification (a bare name,
        // MLS §18.2) is dropped here: representing it as a ComponentReference
        // corrupts modification consumers that treat entries as values
        // (dimension evaluation of MSL table blocks). Preserving it needs a
        // dedicated AST node (see ANN-002 blocker note).
        None => Ok(empty_expr(target.span)),
    }
}

/// Convert an ElementModificationOrReplaceable to an expression.
/// The input is the inner ElementModificationOrReplaceable type directly.
fn convert_element_mod_or_replaceable(
    modif: &modelica_grammar_trait::ElementModificationOrReplaceable,
) -> Result<rumoca_ir_ast::Expression, anyhow::Error> {
    match &*modif.element_modification_or_replaceable_group {
        modelica_grammar_trait::ElementModificationOrReplaceableGroup::ElementModification(
            elem,
        ) => {
            // Unwrap to get inner ElementModification
            convert_element_modification(
                &elem.element_modification,
                modif.element_modification_or_replaceable_opt0.is_some(),
            )
        }
        modelica_grammar_trait::ElementModificationOrReplaceableGroup::ElementReplaceable(repl) => {
            convert_element_replaceable_redecl(&repl.element_replaceable)
        }
    }
}

impl TryFrom<&modelica_grammar_trait::ArgumentList> for ExpressionList {
    type Error = anyhow::Error;

    fn try_from(
        ast: &modelica_grammar_trait::ArgumentList,
    ) -> std::result::Result<Self, Self::Error> {
        // After grammar change, ast.argument is ModificationArg
        // Extract expressions, modifier flags, and redeclaration metadata from ModificationArgs.
        let mut args = vec![ast.argument.expression.clone()];
        let mut each_flags = vec![ast.argument.each];
        let mut final_flags = vec![ast.argument.r#final];
        let mut redeclare_flags = vec![ast.argument.redeclare];
        let mut replaceable_flags = vec![ast.argument.replaceable];
        for arg in &ast.argument_list_list {
            args.push(arg.argument.expression.clone());
            each_flags.push(arg.argument.each);
            final_flags.push(arg.argument.r#final);
            redeclare_flags.push(arg.argument.redeclare);
            replaceable_flags.push(arg.argument.replaceable);
        }
        refuse_untargeted_arguments(&args)?;
        Ok(ExpressionList {
            args,
            each_flags,
            final_flags,
            redeclare_flags,
            replaceable_flags,
        })
    }
}

/// Refuse a modification argument that names no element. Every reader of a
/// modification finds its element through `modification_target`, so such an
/// argument would be skipped without a word. The one form that has no target
/// by design is the empty expression `convert_element_modification` leaves for
/// a bare name and for `break`, which readers know to skip. No source reaches
/// the refusal today; it keeps a later parser change from bringing back an
/// argument without a target unnoticed.
pub(crate) fn refuse_untargeted_arguments(
    args: &[rumoca_ir_ast::Expression],
) -> anyhow::Result<()> {
    let untargeted = args.iter().find(|arg| {
        arg.modification_target().is_none()
            && !matches!(arg, rumoca_ir_ast::Expression::Empty { .. })
    });
    match untargeted {
        Some(arg) => Err(semantic_error_from_expression(
            "modification argument names no element it modifies",
            arg,
        )),
        None => Ok(()),
    }
}

impl TryFrom<&modelica_grammar_trait::Argument> for rumoca_ir_ast::Expression {
    type Error = anyhow::Error;

    fn try_from(ast: &modelica_grammar_trait::Argument) -> std::result::Result<Self, Self::Error> {
        match ast {
            modelica_grammar_trait::Argument::ElementModificationOrReplaceable(modif) => {
                // Unwrap the wrapper to get the inner ElementModificationOrReplaceable
                convert_element_mod_or_replaceable(&modif.element_modification_or_replaceable)
            }
            modelica_grammar_trait::Argument::ElementRedeclaration(redcl) => {
                // Unwrap the wrapper to get the inner ElementRedeclaration
                convert_element_redeclaration(&redcl.element_redeclaration)
            }
        }
    }
}

impl TryFrom<&modelica_grammar_trait::Argument> for ModificationArg {
    type Error = anyhow::Error;

    fn try_from(ast: &modelica_grammar_trait::Argument) -> std::result::Result<Self, Self::Error> {
        let (each, r#final, redeclare, replaceable) = match ast {
            modelica_grammar_trait::Argument::ElementModificationOrReplaceable(modif) => {
                let emor = &modif.element_modification_or_replaceable;
                let each = emor.element_modification_or_replaceable_opt.is_some();
                let r#final = emor.element_modification_or_replaceable_opt0.is_some();
                let replaceable = matches!(
                    *emor.element_modification_or_replaceable_group,
                    modelica_grammar_trait::ElementModificationOrReplaceableGroup::ElementReplaceable(_)
                );
                (each, r#final, false, replaceable)
            }
            modelica_grammar_trait::Argument::ElementRedeclaration(redecl) => {
                // Redeclarations have their own each/final flags inside element_redeclaration
                let each = redecl
                    .element_redeclaration
                    .element_redeclaration_opt
                    .is_some();
                let r#final = redecl
                    .element_redeclaration
                    .element_redeclaration_opt0
                    .is_some();
                (each, r#final, true, false)
            }
        };

        // Use the existing conversion to get the expression
        let expression: rumoca_ir_ast::Expression = ast.try_into()?;

        Ok(ModificationArg {
            expression,
            each,
            r#final,
            redeclare,
            replaceable,
        })
    }
}

/// A tuple or parenthesized expression has no modification flags.
#[derive(Clone, Debug)]
pub struct OutputExpressions(TakeCell<Vec<rumoca_ir_ast::Expression>>);

impl OutputExpressions {
    pub(crate) fn take(&self) -> Vec<rumoca_ir_ast::Expression> {
        self.0.take()
    }
}

impl TryFrom<&modelica_grammar_trait::OutputExpressionList> for OutputExpressions {
    type Error = anyhow::Error;

    fn try_from(
        ast: &modelica_grammar_trait::OutputExpressionList,
    ) -> std::result::Result<Self, Self::Error> {
        let mut args = Vec::new();
        if let Some(opt) = &ast.output_expression_list_opt {
            args.push((*opt.expression).clone());
        } else if let Some(first) = ast.output_expression_list_list.first() {
            args.push(empty_expr(token_span(&first.comma)?));
        }
        for expr in &ast.output_expression_list_list {
            let output = match &expr.output_expression_list_opt0 {
                Some(opt) => (*opt.expression).clone(),
                None => empty_expr(token_span(&expr.comma)?),
            };
            args.push(output);
        }
        Ok(Self(TakeCell::new(args)))
    }
}

impl TryFrom<&modelica_grammar_trait::FunctionCallArgs> for FunctionCallArguments {
    type Error = anyhow::Error;

    fn try_from(
        ast: &modelica_grammar_trait::FunctionCallArgs,
    ) -> std::result::Result<Self, Self::Error> {
        let delimiter_span = merge_spans(token_span(&ast.l_paren)?, token_span(&ast.r_paren)?);
        if let Some(opt) = &ast.function_call_args_opt {
            let args = opt.function_arguments.args.clone();
            let each_flags = opt.function_arguments.each_flags.clone();
            let final_flags = opt.function_arguments.final_flags.clone();
            let redeclare_flags = opt.function_arguments.redeclare_flags.clone();
            let replaceable_flags = opt.function_arguments.replaceable_flags.clone();
            Ok(FunctionCallArguments {
                args,
                each_flags,
                final_flags,
                redeclare_flags,
                replaceable_flags,
                delimiter_span,
            })
        } else {
            Ok(FunctionCallArguments {
                args: vec![],
                each_flags: vec![],
                final_flags: vec![],
                redeclare_flags: vec![],
                replaceable_flags: vec![],
                delimiter_span,
            })
        }
    }
}

/// Convert ExpressionList to Vec<Expression>.
fn expr_list_to_vec(el: &modelica_grammar_trait::ExpressionList) -> Vec<rumoca_ir_ast::Expression> {
    let mut elements = vec![(*el.expression).clone()];
    for item in &el.expression_list_list {
        elements.push((*item.expression).clone());
    }
    elements
}

/// Convert a RangePrimary (matrix literal) to an Expression.
fn convert_range_primary(
    rp: &modelica_grammar_trait::RangePrimary,
) -> anyhow::Result<rumoca_ir_ast::Expression> {
    let span = merge_spans(token_span(&rp.l_bracket)?, token_span(&rp.r_bracket)?);
    // First row
    let first_row = expr_list_to_vec(&rp.expression_list);
    let first_row_span = required_expression_list_span(&first_row, "matrix row")?;

    // Check if there are additional rows (semicolons)
    if rp.range_primary_list.is_empty() {
        // Single row: [1, 2, 3] - just return as matrix Array
        Ok(rumoca_ir_ast::Expression::Array {
            span,
            elements: first_row,
            kind: rumoca_core::ArrayConstructor::Horizontal,
        })
    } else {
        // Multiple rows: [1, 2; 3, 4] - create array of row arrays
        let mut rows = vec![rumoca_ir_ast::Expression::Array {
            span: first_row_span,
            elements: first_row,
            kind: rumoca_core::ArrayConstructor::Horizontal,
        }];
        for row_item in &rp.range_primary_list {
            let row = expr_list_to_vec(&row_item.expression_list);
            let span = required_expression_list_span(&row, "matrix row")?;
            rows.push(rumoca_ir_ast::Expression::Array {
                span,
                elements: row,
                kind: rumoca_core::ArrayConstructor::Horizontal,
            });
        }
        Ok(rumoca_ir_ast::Expression::Array {
            span,
            elements: rows,
            kind: rumoca_core::ArrayConstructor::Vertical,
        })
    }
}

/// Convert an OutputPrimary (parenthesized expression or tuple) to an Expression.
fn convert_output_primary(
    primary: &modelica_grammar_trait::OutputPrimary,
) -> Result<rumoca_ir_ast::Expression, anyhow::Error> {
    let span = merge_spans(token_span(&primary.l_paren)?, token_span(&primary.r_paren)?);
    let mut elements = primary.output_expression_list.take();
    let base = match elements.len() {
        0 => empty_expr(span),
        1 => rumoca_ir_ast::Expression::Parenthesized {
            span,
            inner: Arc::new(elements.pop().unwrap()),
        },
        _ => rumoca_ir_ast::Expression::Tuple { span, elements },
    };

    if let Some(opt) = &primary.output_primary_opt {
        match &*opt.output_primary_opt_group {
            modelica_grammar_trait::OutputPrimaryOptGroup::ArraySubscripts(subs) => {
                Ok(rumoca_ir_ast::Expression::ArrayIndex {
                    span: merge_spans(base.span(), subs.array_subscripts.delimiter_span),
                    base: Arc::new(base),
                    subscripts: subs.array_subscripts.subscripts.clone(),
                })
            }
            modelica_grammar_trait::OutputPrimaryOptGroup::DotIdent(field) => {
                Ok(rumoca_ir_ast::Expression::FieldAccess {
                    span: merge_spans(base.span(), token_span(&field.ident)?),
                    base: Arc::new(base),
                    field: field.ident.text.to_string(),
                    field_def_id: None,
                })
            }
        }
    } else {
        Ok(base)
    }
}

/// Convert a GlobalFunctionCall (der, initial, pure) to an Expression.
///
/// Handles optional array subscripts after the function call: `der(x)[i]`
fn convert_global_function_call(
    gfc: &modelica_grammar_trait::GlobalFunctionCall,
) -> anyhow::Result<rumoca_ir_ast::Expression> {
    let tok = match &*gfc.global_function_call_group {
        modelica_grammar_trait::GlobalFunctionCallGroup::Der(expr) => expr.der.der.clone(),
        modelica_grammar_trait::GlobalFunctionCallGroup::Initial(expr) => {
            expr.initial.initial.clone()
        }
        modelica_grammar_trait::GlobalFunctionCallGroup::Pure(expr) => expr.pure.pure.clone(),
    };
    let part = rumoca_ir_ast::ComponentRefPart {
        ident: tok.clone().into(),
        subs: None,
        def_id: None,
    };
    let comp = rumoca_ir_ast::ComponentReference {
        local: false,
        span: token_span(&tok.clone().into())?,
        parts: vec![part],
        qualified_display_name: None,
    };
    let args = gfc.function_call_args.args.clone();
    let func_call = rumoca_ir_ast::Expression::FunctionCall {
        span: parsed_call_span(&comp, &gfc.function_call_args),
        comp,
        args,
        is_partial_application: false,
    };

    // If there are subscripts, wrap in ArrayIndex
    Ok(match &gfc.global_function_call_opt {
        Some(opt) => rumoca_ir_ast::Expression::ArrayIndex {
            span: merge_spans(func_call.span(), opt.array_subscripts.delimiter_span),
            base: Arc::new(func_call),
            subscripts: opt.array_subscripts.subscripts.clone(),
        },
        None => func_call,
    })
}

fn convert_unsigned_number(
    number: &modelica_grammar_trait::UnsignedNumber,
) -> anyhow::Result<rumoca_ir_ast::Expression> {
    match number {
        modelica_grammar_trait::UnsignedNumber::UnsignedInteger(unsigned_int) => {
            Ok(rumoca_ir_ast::Expression::Terminal {
                terminal_type: rumoca_ir_ast::TerminalType::UnsignedInteger,
                token: unsigned_int.unsigned_integer.clone(),
                span: token_span(&unsigned_int.unsigned_integer)?,
            })
        }
        modelica_grammar_trait::UnsignedNumber::UnsignedReal(unsigned_real) => {
            Ok(rumoca_ir_ast::Expression::Terminal {
                terminal_type: rumoca_ir_ast::TerminalType::UnsignedReal,
                token: unsigned_real.unsigned_real.clone(),
                span: token_span(&unsigned_real.unsigned_real)?,
            })
        }
    }
}

impl TryFrom<&modelica_grammar_trait::ComponentPrimary> for PrecedenceExpression {
    type Error = anyhow::Error;

    fn try_from(primary: &modelica_grammar_trait::ComponentPrimary) -> anyhow::Result<Self> {
        let Some(args) = &primary.component_primary_opt else {
            return Ok(Self::new(rumoca_ir_ast::Expression::ComponentReference(
                primary.component_reference.clone(),
            )));
        };
        let comp = primary.component_reference.clone();
        let func_call = rumoca_ir_ast::Expression::FunctionCall {
            span: parsed_call_span(&comp, &args.function_call_args),
            comp,
            args: args.function_call_args.args.clone(),
            is_partial_application: false,
        };
        Ok(Self::new(match &args.component_primary_opt0 {
            Some(subs) => rumoca_ir_ast::Expression::ArrayIndex {
                span: merge_spans(func_call.span(), subs.array_subscripts.delimiter_span),
                base: Arc::new(func_call),
                subscripts: subs.array_subscripts.subscripts.clone(),
            },
            None => func_call,
        }))
    }
}

impl TryFrom<&modelica_grammar_trait::Primary> for rumoca_ir_ast::Expression {
    type Error = anyhow::Error;

    fn try_from(ast: &modelica_grammar_trait::Primary) -> std::result::Result<Self, Self::Error> {
        match &ast {
            modelica_grammar_trait::Primary::ComponentPrimary(comp) => {
                Ok(*comp.component_primary.take())
            }
            modelica_grammar_trait::Primary::UnsignedNumber(unsigned_num) => {
                convert_unsigned_number(&unsigned_num.unsigned_number)
            }
            modelica_grammar_trait::Primary::String(string) => {
                Ok(rumoca_ir_ast::Expression::Terminal {
                    terminal_type: rumoca_ir_ast::TerminalType::String,
                    token: string.string.clone(),
                    span: token_span(&string.string)?,
                })
            }
            modelica_grammar_trait::Primary::True(bool) => {
                Ok(rumoca_ir_ast::Expression::Terminal {
                    terminal_type: rumoca_ir_ast::TerminalType::Bool,
                    token: bool.r#true.r#true.clone().into(),
                    span: token_span(&bool.r#true.r#true.clone().into())?,
                })
            }
            modelica_grammar_trait::Primary::False(bool) => {
                Ok(rumoca_ir_ast::Expression::Terminal {
                    terminal_type: rumoca_ir_ast::TerminalType::Bool,
                    token: bool.r#false.r#false.clone().into(),
                    span: token_span(&bool.r#false.r#false.clone().into())?,
                })
            }
            modelica_grammar_trait::Primary::End(end) => Ok(rumoca_ir_ast::Expression::Terminal {
                terminal_type: rumoca_ir_ast::TerminalType::End,
                token: end.end.end.clone().into(),
                span: token_span(&end.end.end.clone().into())?,
            }),
            modelica_grammar_trait::Primary::ArrayPrimary(arr) => {
                match &arr.array_primary.array_primary_opt {
                    Some(opt) => collect_array_elements(
                        &opt.array_arguments,
                        merge_spans(
                            token_span(&arr.array_primary.l_brace)?,
                            token_span(&arr.array_primary.r_brace)?,
                        ),
                    ),
                    None => Ok(rumoca_ir_ast::Expression::Array {
                        span: merge_spans(
                            token_span(&arr.array_primary.l_brace)?,
                            token_span(&arr.array_primary.r_brace)?,
                        ),
                        elements: vec![],
                        kind: rumoca_core::ArrayConstructor::Array,
                    }),
                }
            }
            modelica_grammar_trait::Primary::RangePrimary(range) => {
                convert_range_primary(&range.range_primary)
            }
            modelica_grammar_trait::Primary::OutputPrimary(output) => {
                convert_output_primary(&output.output_primary)
            }
            modelica_grammar_trait::Primary::GlobalFunctionCall(expr) => {
                convert_global_function_call(&expr.global_function_call)
            }
        }
    }
}

impl TryFrom<&modelica_grammar_trait::Factor> for PrecedenceExpression {
    type Error = anyhow::Error;

    fn try_from(ast: &modelica_grammar_trait::Factor) -> std::result::Result<Self, Self::Error> {
        let value = match ast.factor_list.as_slice() {
            [] => ast.primary.take(),
            [power] => {
                let op = match &*power.factor_list_group {
                    modelica_grammar_trait::FactorListGroup::Circumflex(_) => {
                        rumoca_core::OpBinary::Exp
                    }
                    modelica_grammar_trait::FactorListGroup::DotCircumflex(_) => {
                        rumoca_core::OpBinary::ExpElem
                    }
                };
                infix(op, ast.primary.take(), power.primary.take())
            }
            // Modelica's factor grammar permits at most one exponentiation
            // operator.  The recovery grammar is more permissive, so reject
            // the extra operators here instead of silently dropping them.
            _ => anyhow::bail!("multiple exponentiation operators require explicit parentheses"),
        };
        Ok(Self(TakeCell::new(value)))
    }
}

impl TryFrom<&modelica_grammar_trait::Term> for PrecedenceExpression {
    type Error = anyhow::Error;

    fn try_from(ast: &modelica_grammar_trait::Term) -> std::result::Result<Self, Self::Error> {
        let mut lhs = ast.factor.take();
        for factor in &ast.term_list {
            lhs = infix(
                mul_op_to_binary(&factor.mul_operator),
                lhs,
                factor.factor.take(),
            );
        }
        Ok(Self(TakeCell::new(lhs)))
    }
}

impl TryFrom<&modelica_grammar_trait::ArithmeticExpression> for PrecedenceExpression {
    type Error = anyhow::Error;

    fn try_from(
        ast: &modelica_grammar_trait::ArithmeticExpression,
    ) -> std::result::Result<Self, Self::Error> {
        let term = ast.term.take();
        let mut lhs = match &ast.arithmetic_expression_opt {
            Some(opt) => Box::new(rumoca_ir_ast::Expression::Unary {
                op: add_op_to_unary(&opt.add_operator),
                span: merge_spans(add_op_span(&opt.add_operator)?, term.span()),
                rhs: Arc::from(term),
            }),
            None => term,
        };

        for term in &ast.arithmetic_expression_list {
            lhs = infix(add_op_to_binary(&term.add_operator), lhs, term.term.take());
        }
        Ok(Self(TakeCell::new(lhs)))
    }
}

impl TryFrom<&modelica_grammar_trait::Relation> for PrecedenceExpression {
    type Error = anyhow::Error;

    fn try_from(ast: &modelica_grammar_trait::Relation) -> std::result::Result<Self, Self::Error> {
        let lhs = ast.arithmetic_expression.take();
        let value = match &ast.relation_opt {
            Some(relation) => {
                let op = match &*relation.relational_operator {
                    modelica_grammar_trait::RelationalOperator::EquEqu(_) => {
                        rumoca_core::OpBinary::Eq
                    }
                    modelica_grammar_trait::RelationalOperator::GT(_) => rumoca_core::OpBinary::Gt,
                    modelica_grammar_trait::RelationalOperator::LT(_) => rumoca_core::OpBinary::Lt,
                    modelica_grammar_trait::RelationalOperator::GTEqu(_) => {
                        rumoca_core::OpBinary::Ge
                    }
                    modelica_grammar_trait::RelationalOperator::LTEqu(_) => {
                        rumoca_core::OpBinary::Le
                    }
                    modelica_grammar_trait::RelationalOperator::LTGT(_) => {
                        rumoca_core::OpBinary::Neq
                    }
                };
                infix(op, lhs, relation.arithmetic_expression.take())
            }
            None => lhs,
        };
        Ok(Self(TakeCell::new(value)))
    }
}

impl TryFrom<&modelica_grammar_trait::LogicalFactor> for PrecedenceExpression {
    type Error = anyhow::Error;

    fn try_from(
        ast: &modelica_grammar_trait::LogicalFactor,
    ) -> std::result::Result<Self, Self::Error> {
        let relation = ast.relation.take();
        let value = match &ast.logical_factor_opt {
            Some(opt) => Box::new(rumoca_ir_ast::Expression::Unary {
                op: rumoca_core::OpUnary::Not,
                span: merge_spans(token_span(&opt.not.not)?, relation.span()),
                rhs: Arc::from(relation),
            }),
            None => relation,
        };
        Ok(Self(TakeCell::new(value)))
    }
}

impl TryFrom<&modelica_grammar_trait::LogicalTerm> for PrecedenceExpression {
    type Error = anyhow::Error;

    fn try_from(
        ast: &modelica_grammar_trait::LogicalTerm,
    ) -> std::result::Result<Self, Self::Error> {
        let mut lhs = ast.logical_factor.take();
        for term in &ast.logical_term_list {
            lhs = infix(rumoca_core::OpBinary::And, lhs, term.logical_factor.take());
        }
        Ok(Self(TakeCell::new(lhs)))
    }
}

impl TryFrom<&modelica_grammar_trait::LogicalExpression> for PrecedenceExpression {
    type Error = anyhow::Error;

    fn try_from(
        ast: &modelica_grammar_trait::LogicalExpression,
    ) -> std::result::Result<Self, Self::Error> {
        let mut lhs = ast.logical_term.take();
        for term in &ast.logical_expression_list {
            lhs = infix(rumoca_core::OpBinary::Or, lhs, term.logical_term.take());
        }
        Ok(Self(TakeCell::new(lhs)))
    }
}

impl TryFrom<&modelica_grammar_trait::SimpleExpression> for BoxedExpression {
    type Error = anyhow::Error;

    fn try_from(
        ast: &modelica_grammar_trait::SimpleExpression,
    ) -> std::result::Result<Self, Self::Error> {
        let start = ast.logical_expression.take();
        let Some(range) = &ast.simple_expression_opt else {
            return Ok(Self(start));
        };
        let first = range.logical_expression.take();
        let (step, end) = match &range.simple_expression_opt0 {
            Some(tail) => (Some(Arc::from(first)), tail.logical_expression.take()),
            None => (None, first),
        };
        Ok(Self(Box::new(rumoca_ir_ast::Expression::Range {
            span: merge_spans(start.span(), end.span()),
            start: Arc::from(start),
            step,
            end: Arc::from(end),
        })))
    }
}

impl TryFrom<&modelica_grammar_trait::Expression> for rumoca_ir_ast::Expression {
    type Error = anyhow::Error;

    fn try_from(
        ast: &modelica_grammar_trait::Expression,
    ) -> std::result::Result<Self, Self::Error> {
        match &ast {
            modelica_grammar_trait::Expression::SimpleExpression(simple_expression) => {
                Ok((*simple_expression.simple_expression).clone())
            }
            modelica_grammar_trait::Expression::IfExpression(expr) => {
                let if_expr = &expr.if_expression;

                // Build the branches: first the main if, then any elseifs
                let mut branches = Vec::new();

                // The main if branch: condition is expression, result is expression0
                let condition = (*if_expr.expression).clone();
                let then_expr = (*if_expr.expression0).clone();
                branches.push((condition, then_expr));

                // Add any elseif branches from the list
                for elseif in &if_expr.if_expression_list {
                    let elseif_cond = (*elseif.expression).clone();
                    let elseif_expr = (*elseif.expression0).clone();
                    branches.push((elseif_cond, elseif_expr));
                }

                // The else branch is expression1
                let else_branch = Arc::new((*if_expr.expression1).clone());

                Ok(rumoca_ir_ast::Expression::If {
                    span: merge_spans(token_span(&if_expr.r#if.r#if)?, else_branch.span()),
                    branches,
                    else_branch,
                })
            }
        }
    }
}
