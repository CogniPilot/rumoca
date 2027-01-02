//! Standalone pure library functions retain their formal dimensions in Flat.
//! This checked view is for the function ABI only. It has no model variables,
//! equations, events, or solver policy. A call in a simulation is still
//! specialized at the call site and goes through DAE and Solve.
//!
//! Shape variables come only from input axes. Helper calls instantiate those
//! axes with checked caller axes, including columns and slices of proven length.
//! An output initialized with an input may share its caller-owned
//! storage when the shapes coincide and no
//! later use reads the original value. All scalars and arrays must be defined
//! on every path that reads them or returns them.

mod calls;
mod expressions;
mod statements;
mod windows;

use std::collections::BTreeSet;

use indexmap::{IndexMap, IndexSet};
use rumoca_core::{DefId, Function, FunctionInstanceId, FunctionParam, Span, VarName};
use rumoca_ir_flat as flat;
use serde::Serialize;

use crate::CodegenError;
use expressions::Value;
use statements::Step;

type Checked<T> = Result<T, CodegenError>;

fn unsupported(at: Span, fact: &str) -> CodegenError {
    CodegenError::template(format!(
        "unsupported-feature:library-function.{fact} at {at:?}"
    ))
}

/// Render the named pure functions of a compiled library with their original
/// parameterized array bounds. Export names are supplied at the text boundary.
/// References inside a body use only declaration and function instance IDs.
/// Each workspace names an export and the caller-owned type for its local
/// arrays. The caller can retain that storage between invocations.
pub fn render_library_functions(
    model: &flat::Model,
    exports: &[(&str, &str)],
    workspaces: &[(&str, &str)],
    template: &str,
) -> Checked<String> {
    let mut library = Library::new(model);
    let mut symbols = BTreeSet::new();
    for &(name, symbol) in exports {
        if !valid_symbol(symbol) || !symbols.insert(symbol) {
            return Err(CodegenError::template(format!(
                "invalid library export {symbol}"
            )));
        }
        let function = model
            .get_function(&VarName::new(name))
            .ok_or_else(|| CodegenError::template(format!("missing library function {name}")))?;
        library.add(function, Some(symbol))?;
    }
    for &(symbol, storage) in workspaces {
        library.workspace(symbol, storage, &mut symbols)?;
    }
    let context = minijinja::context! { library_functions => &library.functions };
    Ok(crate::codegen::TEMPLATE_ENVIRONMENT.render_named_str(
        "library-functions",
        template,
        context,
    )?)
}

fn valid_symbol(symbol: &str) -> bool {
    symbol.starts_with(|c: char| c.is_ascii_alphabetic())
        && symbol
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || c == '_')
}

struct Library<'a> {
    model: &'a flat::Model,
    functions: Vec<Procedure>,
    completed: IndexMap<FunctionInstanceId, usize>,
    active: IndexSet<FunctionInstanceId>,
}

impl<'a> Library<'a> {
    fn workspace<'s>(
        &mut self,
        export: &str,
        name: &'s str,
        symbols: &mut BTreeSet<&'s str>,
    ) -> Checked<()> {
        let procedure = self
            .functions
            .iter_mut()
            .find(|procedure| procedure.export.as_deref() == Some(export))
            .ok_or_else(|| CodegenError::template(format!("unknown workspace owner {export}")))?;
        if procedure.workspace.is_some()
            || !valid_symbol(name)
            || !name.starts_with(|c: char| c.is_ascii_uppercase())
            || !symbols.insert(name)
        {
            return Err(CodegenError::template(format!(
                "invalid workspace {name} for {export}"
            )));
        }
        procedure.workspace = Some(name.to_owned());
        Ok(())
    }

    fn new(model: &'a flat::Model) -> Self {
        Self {
            model,
            functions: Vec::new(),
            completed: IndexMap::new(),
            active: IndexSet::new(),
        }
    }

    fn add(&mut self, function: &'a Function, export: Option<&str>) -> Checked<usize> {
        let at = function
            .outputs
            .first()
            .ok_or_else(|| {
                CodegenError::template("unsupported-feature:library-function.no-output")
            })?
            .span;
        let id = function
            .instance_id
            .ok_or_else(|| unsupported(at, "missing-instance"))?;
        if function.external.is_some() || !function.pure || function.is_constructor {
            return Err(unsupported(at, "effect"));
        }
        if let Some(&index) = self.completed.get(&id) {
            if let Some(name) = export
                && self.functions[index]
                    .export
                    .replace(name.to_string())
                    .is_some()
            {
                return Err(unsupported(at, "duplicate-export"));
            }
            return Ok(index);
        }
        if !self.active.insert(id) {
            return Err(unsupported(at, "recursion"));
        }
        let mut procedure = Scope::check(self, function)?;
        let index = self.functions.len();
        procedure.index = index;
        procedure.export = export.map(str::to_owned);
        self.functions.push(procedure);
        self.completed.insert(id, index);
        self.active.shift_remove(&id);
        Ok(index)
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
enum Scalar {
    Real,
    Integer,
    Boolean,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
enum Role {
    Input,
    Output,
    Local,
    Binder,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize)]
enum Axis {
    Fixed(usize),
    Parameter(usize),
    Binary(ExtentOp, Box<[Axis; 2]>),
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
enum ExtentOp {
    Add,
    Sub,
    Mul,
    Div,
    Min,
}

/// Scalars and fixed-size vectors can be returned or assigned by value.
/// Runtime-sized arrays stay in a borrowed buffer owned by the caller.
fn by_value(shape: &[Axis]) -> bool {
    matches!(shape, [] | [Axis::Fixed(_)])
}

#[derive(Serialize)]
struct Slot {
    storage: usize,
    scalar: Scalar,
    shape: Vec<Axis>,
    role: Role,
    reused: bool,
    by_value: bool,
    /// A local vector initialized by literals with no subsequent write.
    literal_table: bool,
}

#[derive(Serialize)]
struct Procedure {
    index: usize,
    export: Option<String>,
    workspace: Option<String>,
    inline: rumoca_core::InlineAnnotation,
    /// Only Real and Boolean scalar operations, including every reachable helper.
    /// This excludes checked indexing, integer operations and storage allocation.
    scalar_only: bool,
    dimensions: usize,
    slots: Vec<Slot>,
    body: Vec<Step>,
}

struct Scope<'a, 'm> {
    library: &'a mut Library<'m>,
    dimensions: usize,
    slots: Vec<Slot>,
    ids: IndexMap<DefId, usize>,
    assigned: BTreeSet<usize>,
    scalar_only: bool,
}

impl<'a, 'm> Scope<'a, 'm> {
    fn check(library: &'a mut Library<'m>, function: &Function) -> Checked<Procedure> {
        let mut scope = Self {
            library,
            dimensions: 0,
            slots: Vec::new(),
            ids: IndexMap::new(),
            assigned: BTreeSet::new(),
            scalar_only: true,
        };
        let mut body = Vec::new();
        for p in &function.inputs {
            let id = scope.declare(p, Role::Input)?;
            scope.assigned.insert(id);
        }
        scope.initialize(&function.outputs, Role::Output, &mut body)?;
        scope.initialize(&function.locals, Role::Local, &mut body)?;
        body.extend(scope.block(&function.body, true)?);
        for param in &function.outputs {
            let id = scope.find(param.def_id, param.span)?;
            if !scope.assigned.contains(&id) {
                return Err(unsupported(param.span, "unassigned-output"));
            }
        }
        Ok(Procedure {
            index: 0,
            export: None,
            workspace: None,
            inline: function.inline,
            scalar_only: scope.scalar_only
                && scope
                    .slots
                    .iter()
                    .all(|s| s.shape.is_empty() && s.scalar != Scalar::Integer),
            dimensions: scope.dimensions,
            slots: scope.slots,
            body,
        })
    }

    fn initialize(
        &mut self,
        params: &[FunctionParam],
        role: Role,
        body: &mut Vec<Step>,
    ) -> Checked<()> {
        for p in params {
            let id = self.declare(p, role)?;
            if let Some(value) = &p.default {
                let init = self.assign(id, &[], value, p.span, true)?;
                self.slots[id].literal_table = role == Role::Local
                    && matches!(&init, Step::Update { value, .. } if value.literal_vector());
                body.push(init);
            }
        }
        Ok(())
    }

    fn declare(&mut self, p: &FunctionParam, role: Role) -> Checked<usize> {
        let scalar = match p.type_name.as_str() {
            "Real" => Scalar::Real,
            "Integer" => Scalar::Integer,
            "Boolean" => Scalar::Boolean,
            _ => return Err(unsupported(p.span, "element-type")),
        };
        p.validate_shape_contract()
            .map_err(|_| unsupported(p.span, "declaration-shape"))?;
        if p.shape_expr.len() != p.effective_type.dimensions().len() {
            return Err(unsupported(p.span, "formal-rank"));
        }
        let index = self.bind(p.def_id, scalar, role, p.span)?;
        for sub in &p.shape_expr {
            let axis = self.axis(sub, role, p.span)?;
            self.slots[index].shape.push(axis);
        }
        self.slots[index].by_value = by_value(&self.slots[index].shape);
        Ok(index)
    }

    fn bind(&mut self, id: Option<DefId>, scalar: Scalar, role: Role, at: Span) -> Checked<usize> {
        let id = id.ok_or_else(|| unsupported(at, "missing-declaration"))?;
        let storage = self.slots.len();
        if self.ids.insert(id, storage).is_some() {
            return Err(unsupported(at, "duplicate-declaration"));
        }
        self.slots.push(Slot {
            storage,
            scalar,
            shape: Vec::new(),
            role,
            reused: false,
            by_value: true,
            literal_table: false,
        });
        Ok(storage)
    }

    fn find(&self, id: Option<DefId>, at: Span) -> Checked<usize> {
        id.and_then(|id| self.ids.get(&id).copied())
            .ok_or_else(|| unsupported(at, "out-of-scope"))
    }

    fn read(&self, slot: usize, at: Span) -> Checked<&Slot> {
        let value = &self.slots[slot];
        if value.reused || !self.assigned.contains(&slot) {
            return Err(unsupported(at, "unavailable-value"));
        }
        Ok(value)
    }
}
