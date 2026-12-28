//! Unqualified derivative requests and the function calls they differentiate.
//! Each spelling can be shadowed independently by a declared class.

use rumoca_core::{Location, Span};
use rumoca_ir_ast as ast;

use crate::refusal::{Refusable, Refusal, Rule, Site};

/// The source forms in the differentiation extension register.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Surface {
    Jacobian,
    Vjp,
    Jvp,
    Grad,
}

impl Surface {
    pub(crate) const ALL: [Self; 4] = [Self::Jacobian, Self::Vjp, Self::Jvp, Self::Grad];

    pub(crate) const fn name(self) -> &'static str {
        match self {
            Self::Jacobian => "jacobian",
            Self::Vjp => "vjp",
            Self::Jvp => "jvp",
            Self::Grad => "grad",
        }
    }

    fn syntax(self) -> &'static str {
        match self {
            Self::Jacobian => "jacobian(f(a, b), a)",
            Self::Vjp => "vjp(f(a, b), a, seed)",
            Self::Jvp => "jvp(f(a, b), a, direction)",
            Self::Grad => "grad(f(a, b), a)",
        }
    }
}

/// A recognized differentiation request.
#[derive(Debug, Clone)]
pub(crate) struct CallSite {
    /// Class path from the file's top level to the class holding the call.
    pub(crate) owner: Vec<String>,
    /// Span of the whole `jacobian(…)` call.
    pub(crate) span: Span,
    /// Location of the call, for diagnostics.
    pub(crate) location: Location,
    /// Path parts naming the differentiated function.
    pub(crate) callee: Vec<String>,
    /// Rendered actual arguments of the differentiated call.
    pub(crate) arguments: Vec<String>,
    /// The actual argument expressions as parsed, which is what states the
    /// rank each one carries across the call boundary (JAC-R10).
    pub(crate) actuals: Vec<ast::Expression>,
    /// Rendered text of the argument to differentiate with respect to.
    pub(crate) argument: String,
    pub(crate) form: Surface,
    /// A direction for a forward product, or a cotangent for a reverse product.
    pub(crate) seed: Option<ast::Expression>,
}

struct Active<'a> {
    file: &'a str,
    forms: Vec<Surface>,
}

impl Active<'_> {
    fn lookup(&self, comp: &ast::ComponentReference) -> Option<Surface> {
        let [part] = comp.parts.as_slice() else {
            return None;
        };
        self.forms
            .iter()
            .copied()
            .find(|form| form.name() == part.ident.text.as_ref())
    }

    fn nested(&self, expr: &ast::Expression) -> bool {
        matches!(expr, ast::Expression::FunctionCall { comp, .. } if self.lookup(comp).is_some())
            || children(expr).iter().any(|child| self.nested(child))
    }
}

/// A file declaring its own function retains that spelling throughout the file.
pub(crate) fn collect(definition: &ast::StoredDefinition, file: &str) -> Refusable<Vec<CallSite>> {
    let forms = Surface::ALL
        .into_iter()
        .filter(|form| {
            let name = form.name();
            !definition.classes.contains_key(name)
                && !definition
                    .classes
                    .values()
                    .any(|class| declares_surface(class, name))
        })
        .collect::<Vec<_>>();
    let mut found = Vec::new();
    if !forms.is_empty() {
        let active = Active { file, forms };
        for (name, class) in &definition.classes {
            collect_in_class(class, &mut vec![name.clone()], &active, &mut found)?;
        }
    }
    Ok(found)
}

fn declares_surface(class: &ast::ClassDef, name: &str) -> bool {
    class.classes.contains_key(name)
        || class
            .classes
            .values()
            .any(|nested| declares_surface(nested, name))
}

fn collect_in_class(
    class: &ast::ClassDef,
    path: &mut Vec<String>,
    active: &Active<'_>,
    found: &mut Vec<CallSite>,
) -> Refusable<()> {
    for component in class.components.values() {
        if let Some(binding) = &component.binding {
            collect_in_expression(binding, path, active, found)?;
        }
    }
    for equation in class.equations.iter().chain(&class.initial_equations) {
        collect_in_equation(equation, path, active, found)?;
    }
    for statement in class
        .algorithms
        .iter()
        .chain(&class.initial_algorithms)
        .flatten()
    {
        collect_in_statement(statement, path, active, found)?;
    }
    for (name, nested) in &class.classes {
        path.push(name.clone());
        collect_in_class(nested, path, active, found)?;
        path.pop();
    }
    Ok(())
}

fn collect_in_equation(
    equation: &ast::Equation,
    path: &mut Vec<String>,
    active: &Active<'_>,
    found: &mut Vec<CallSite>,
) -> Refusable<()> {
    match equation {
        ast::Equation::Simple { lhs, rhs } => {
            collect_in_expression(lhs, path, active, found)?;
            collect_in_expression(rhs, path, active, found)
        }
        ast::Equation::For { equations, .. } => {
            for nested in equations {
                collect_in_equation(nested, path, active, found)?;
            }
            Ok(())
        }
        ast::Equation::When(blocks) => {
            for block in blocks {
                collect_in_expression(&block.cond, path, active, found)?;
                for nested in &block.eqs {
                    collect_in_equation(nested, path, active, found)?;
                }
            }
            Ok(())
        }
        ast::Equation::If {
            cond_blocks,
            else_block,
        } => {
            for block in cond_blocks {
                collect_in_expression(&block.cond, path, active, found)?;
                for nested in &block.eqs {
                    collect_in_equation(nested, path, active, found)?;
                }
            }
            for nested in else_block.iter().flatten() {
                collect_in_equation(nested, path, active, found)?;
            }
            Ok(())
        }
        ast::Equation::FunctionCall { args, .. } => {
            for argument in args {
                collect_in_expression(argument, path, active, found)?;
            }
            Ok(())
        }
        ast::Equation::Empty | ast::Equation::Connect { .. } | ast::Equation::Assert { .. } => {
            Ok(())
        }
    }
}

fn collect_in_statement(
    statement: &ast::Statement,
    path: &mut Vec<String>,
    active: &Active<'_>,
    found: &mut Vec<CallSite>,
) -> Refusable<()> {
    match statement {
        ast::Statement::Assignment { value, .. } => {
            collect_in_expression(value, path, active, found)
        }
        ast::Statement::For { equations, .. } => {
            for nested in equations {
                collect_in_statement(nested, path, active, found)?;
            }
            Ok(())
        }
        ast::Statement::While(block) => {
            for nested in &block.stmts {
                collect_in_statement(nested, path, active, found)?;
            }
            Ok(())
        }
        ast::Statement::If {
            cond_blocks,
            else_block,
        } => {
            for block in cond_blocks {
                for nested in &block.stmts {
                    collect_in_statement(nested, path, active, found)?;
                }
            }
            for nested in else_block.iter().flatten() {
                collect_in_statement(nested, path, active, found)?;
            }
            Ok(())
        }
        ast::Statement::When(blocks) => {
            for block in blocks {
                for nested in &block.stmts {
                    collect_in_statement(nested, path, active, found)?;
                }
            }
            Ok(())
        }
        ast::Statement::FunctionCall { args, .. } => {
            for argument in args {
                collect_in_expression(argument, path, active, found)?;
            }
            Ok(())
        }
        _ => Ok(()),
    }
}

fn collect_in_expression(
    expression: &ast::Expression,
    path: &mut Vec<String>,
    active: &Active<'_>,
    found: &mut Vec<CallSite>,
) -> Refusable<()> {
    if let ast::Expression::FunctionCall {
        comp, args, span, ..
    } = expression
        && let Some(form) = active.lookup(comp)
    {
        if args.iter().any(|arg| active.nested(arg)) {
            return Err(Refusal::new(
                Rule::CallForm,
                Site::at(active.file, comp.get_location()),
                "nested derivative requests need separate assignments",
            ));
        }
        found.push(read_call_site(path, comp, args, *span, active.file, form)?);
        return Ok(());
    }
    for child in children(expression) {
        collect_in_expression(child, path, active, found)?;
    }
    Ok(())
}

fn read_call_site(
    path: &[String],
    comp: &ast::ComponentReference,
    args: &[ast::Expression],
    span: Span,
    file: &str,
    form: Surface,
) -> Refusable<CallSite> {
    let location = comp
        .get_location()
        .cloned()
        .unwrap_or_else(Location::default);
    let site = Site::at(file, Some(&location));
    let (args, seed) = match (form, args) {
        (Surface::Jacobian | Surface::Grad, [_, _]) => (args, None),
        (Surface::Vjp | Surface::Jvp, [_, _, seed]) => (&args[..2], Some(seed.clone())),
        _ => {
            return Err(Refusal::new(
                Rule::CallForm,
                site,
                format!("the recognized form is {}", form.syntax()),
            ));
        }
    };
    let [
        ast::Expression::FunctionCall {
            comp: callee,
            args: callee_args,
            is_partial_application: false,
            ..
        },
        differentiated,
    ] = args
    else {
        return Err(Refusal::new(
            Rule::CallForm,
            site,
            format!("the recognized form is {}", form.syntax()),
        ));
    };
    let argument = differentiated.to_string();
    let arguments: Vec<String> = callee_args.iter().map(ToString::to_string).collect();
    let matches = arguments.iter().filter(|text| **text == argument).count();
    if matches != 1 {
        return Err(Refusal::new(
            Rule::CallForm,
            site,
            format!(
                "`{argument}` appears {matches} times among the arguments of `{callee}`; it must \
                 appear exactly once"
            ),
        ));
    }
    if !matches!(differentiated, ast::Expression::ComponentReference(_)) {
        return Err(Refusal::new(
            Rule::CallForm,
            site,
            format!("`{argument}` is not a plain argument reference"),
        ));
    }
    Ok(CallSite {
        owner: path.to_vec(),
        span,
        location,
        callee: callee
            .parts
            .iter()
            .map(|part| part.ident.text.to_string())
            .collect(),
        arguments,
        actuals: callee_args.to_vec(),
        argument,
        form,
        seed,
    })
}

/// The immediate subexpressions of `expression`.
pub(crate) fn children(expression: &ast::Expression) -> Vec<&ast::Expression> {
    match expression {
        ast::Expression::Range {
            start, step, end, ..
        } => {
            let mut children = vec![start.as_ref()];
            children.extend(step.as_deref());
            children.push(end.as_ref());
            children
        }
        ast::Expression::Unary { rhs, .. } => vec![rhs.as_ref()],
        ast::Expression::Binary { lhs, rhs, .. } => vec![lhs.as_ref(), rhs.as_ref()],
        ast::Expression::FunctionCall { args, .. }
        | ast::Expression::Array { elements: args, .. }
        | ast::Expression::Tuple { elements: args, .. } => args.iter().collect(),
        ast::Expression::ClassModification {
            modifications,
            binding,
            ..
        } => modifications.iter().chain(binding.as_deref()).collect(),
        ast::Expression::NamedArgument { value, .. } => vec![value.as_ref()],
        ast::Expression::Modification { value, .. } => vec![value.as_ref()],
        ast::Expression::If {
            branches,
            else_branch,
            ..
        } => {
            let mut children: Vec<&ast::Expression> = Vec::new();
            for (condition, value) in branches {
                children.push(condition);
                children.push(value);
            }
            children.push(else_branch.as_ref());
            children
        }
        ast::Expression::Parenthesized { inner, .. } => vec![inner.as_ref()],
        ast::Expression::ArrayComprehension { expr, filter, .. } => {
            let mut children = vec![expr.as_ref()];
            children.extend(filter.as_deref());
            children
        }
        ast::Expression::ArrayIndex { base, .. } => vec![base.as_ref()],
        ast::Expression::FieldAccess { base, .. } => vec![base.as_ref()],
        ast::Expression::Empty { .. }
        | ast::Expression::Terminal { .. }
        | ast::Expression::ComponentReference(_) => Vec::new(),
    }
}
