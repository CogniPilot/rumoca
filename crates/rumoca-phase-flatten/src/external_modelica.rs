//! Compiler-owned Modelica implementations of foreign declarations (FLAT-C09).

mod initialization;

use rumoca_core::{
    BuiltinFunction, ComponentRefPart, ComponentReference, DefId, Expression, Function,
    FunctionParam, Literal, OpBinary, Statement, Subscript,
};
use rumoca_ir_ast as ast;

pub(crate) use initialization::bind_initialization_inputs;

/// The source closure needed during resolution. Substitution still requires
/// the exact resolved interface and standard linkage below.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Implementation {
    Fft,
    StringHash,
    GlobalSeed,
}

impl Implementation {
    pub fn requested_by(class: &ast::ClassDef) -> Option<Self> {
        let external = class.external.as_ref()?;
        if !class.purity_declared || external.language.as_deref().unwrap_or("C") != "C" {
            return None;
        }
        match (class.pure, external.function_name.as_ref()?.text.as_ref()) {
            (true, "ModelicaFFT_kiss_fftr") => Some(Self::Fft),
            (true, "ModelicaStrings_hashString") => Some(Self::StringHash),
            (false, "ModelicaRandom_automaticGlobalSeed") => Some(Self::GlobalSeed),
            _ => None,
        }
    }

    /// A bare dollar is not a Modelica identifier.
    pub fn private_package(self) -> &'static str {
        match self {
            Self::Fft => "$RumocaFFT",
            Self::StringHash => "$RumocaStrings",
            Self::GlobalSeed => "$RumocaGlobalSeed",
        }
    }

    fn target(self, tree: &ast::ClassTree) -> Option<DefId> {
        let member = match self {
            Self::Fft => "amplitudesAndPhases",
            Self::StringHash => "hashString",
            Self::GlobalSeed => "seedFromHost",
        };
        tree.definitions
            .classes
            .get(self.private_package())?
            .classes
            .get(member)?
            .def_id
    }
}

/// Retain the implementation in the same source closure as the external.
pub fn implementation(tree: &ast::ClassTree, class: &ast::ClassDef) -> Option<DefId> {
    Implementation::requested_by(class)?.target(tree)
}

pub(crate) fn bind(
    function: &mut Function,
    tree: &ast::ClassTree,
    index: &ast::ClassDefIndex<'_>,
    class: &ast::ClassDef,
) {
    let Some(call) = implementation_call(function, tree, index, class) else {
        return;
    };
    function.external = None;
    function.locals.clear();
    function.body.push(call);
}

fn implementation_call(
    function: &Function,
    tree: &ast::ClassTree,
    index: &ast::ClassDefIndex<'_>,
    class: &ast::ClassDef,
) -> Option<Statement> {
    let implementation = Implementation::requested_by(class)?;
    let target = implementation.target(tree)?;
    integer_return(function, tree, class)?;
    let arg = match implementation {
        Implementation::Fft => fft_argument(function, tree, class)?,
        Implementation::StringHash => hash_argument(function, tree)?,
        // Only a model initial equation can supply the two host parameters.
        Implementation::GlobalSeed => return None,
    };
    let outputs = function
        .outputs
        .iter()
        .map(|param| {
            let part = ComponentRefPart {
                ident: param.name.clone(),
                span: param.span,
                subs: Vec::new(),
                def_id: param.def_id?,
            };
            Some(Some(
                ComponentReference::construct(false, param.span, vec![part]).ok()?,
            ))
        })
        .collect::<Option<Vec<_>>>()?;
    Some(Statement::FunctionCall {
        comp: crate::functions::class_path_reference(index, target, function.span)?,
        args: vec![arg],
        outputs,
        span: function.span,
    })
}

fn integer_return(function: &Function, tree: &ast::ClassTree, class: &ast::ClassDef) -> Option<()> {
    let status = function.outputs.first()?;
    let result = class.external.as_ref()?.output.as_ref()?;
    let [return_part] = result.parts.as_slice() else {
        return None;
    };
    if !function.body.is_empty()
        || function.is_constructor
        || return_part.subs.is_some()
        || return_part.def_id? != status.def_id?
        || status.effective_type.canonical_type() != tree.type_table.integer()
        || !status.dimensions().is_empty()
        || status.default.is_some()
    {
        return None;
    }
    Some(())
}

fn hash_argument(function: &Function, tree: &ast::ClassTree) -> Option<Expression> {
    let ([input], [], [_]) = (
        function.inputs.as_slice(),
        function.locals.as_slice(),
        function.outputs.as_slice(),
    ) else {
        return None;
    };
    let external = function.external.as_ref()?;
    let [value] = external.args.as_slice() else {
        return None;
    };
    (input.effective_type.canonical_type() == tree.type_table.string()
        && input.dimensions().is_empty()
        && plain(value, input)
        && standard_linkage(external, "#include \"ModelicaStrings.h\""))
    .then(|| value.clone())
}

fn fft_argument(
    function: &Function,
    tree: &ast::ClassTree,
    class: &ast::ClassDef,
) -> Option<Expression> {
    let ([input], [work], [_, amplitudes, phases]) = (
        function.inputs.as_slice(),
        function.locals.as_slice(),
        function.outputs.as_slice(),
    ) else {
        return None;
    };
    let external = function.external.as_ref()?;
    let [u, n, scratch, len, a, p] = external.args.as_slice() else {
        return None;
    };
    if !class
        .components
        .values()
        .any(|c| c.is_protected && c.def_id == work.def_id)
        || ![input, work, amplitudes, phases].iter().all(|param| {
            param.effective_type.canonical_type() == tree.type_table.real()
                && param.dimensions().len() == 1
        })
        || !matches!(input.shape_expr.as_slice(), [Subscript::Colon { .. }])
        || ![work, amplitudes, phases]
            .iter()
            .all(|param| param.default.is_none())
        || !bins(extent(amplitudes)?, input)
        || !bins(extent(phases)?, input)
        || !workspace(extent(work)?, input)
        || !plain(u, input)
        || !size(n, input)
        || !plain(scratch, work)
        || !size(len, work)
        || !plain(a, amplitudes)
        || !plain(p, phases)
        || !standard_linkage(external, "#include \"ModelicaFFT.h\"")
    {
        return None;
    }
    Some(u.clone())
}

fn standard_linkage(external: &rumoca_core::ExternalFunction, header: &str) -> bool {
    external.annotations.iter().all(|annotation| {
        let [name] = annotation.name.as_slice() else {
            return false;
        };
        let Expression::Literal {
            value: Literal::String(value),
            ..
        } = &annotation.value
        else {
            return false;
        };
        (name == "Include" && value == header)
            || matches!(
                (name.as_str(), value.as_str()),
                ("Library", "ModelicaExternalC")
                    | (
                        "IncludeDirectory",
                        "modelica://Modelica/Resources/C-Sources"
                    )
            )
    })
}

fn plain(expr: &Expression, param: &FunctionParam) -> bool {
    matches!(expr, Expression::VarRef {name, subscripts, ..}
        if subscripts.is_empty() && matches!(name.parts(), [part]
            if Some(part.def_id) == param.def_id && part.subs.is_empty()))
}

fn extent(param: &FunctionParam) -> Option<&Expression> {
    match param.shape_expr.as_slice() {
        [Subscript::Expr { expr, .. }] => Some(expr),
        _ => None,
    }
}

fn integer(expr: &Expression, expected: i64) -> bool {
    matches!(expr, Expression::Literal {value: Literal::Integer(i), ..} if *i == expected)
}

fn size(expr: &Expression, vector: &FunctionParam) -> bool {
    matches!(expr, Expression::BuiltinCall {function: BuiltinFunction::Size, args, ..}
        if matches!(args.as_slice(), [v, dim] if plain(v, vector) && integer(dim, 1)))
}

fn bins(expr: &Expression, input: &FunctionParam) -> bool {
    let Expression::Binary {
        op: OpBinary::Add,
        lhs,
        rhs,
        ..
    } = expr
    else {
        return false;
    };
    integer(rhs, 1)
        && matches!(lhs.as_ref(), Expression::BuiltinCall {function: BuiltinFunction::Div, args, ..}
        if matches!(args.as_slice(), [n, divisor] if size(n, input) && integer(divisor, 2)))
}

fn workspace(expr: &Expression, input: &FunctionParam) -> bool {
    let Expression::Binary {
        op: OpBinary::Add,
        lhs,
        rhs,
        ..
    } = expr
    else {
        return false;
    };
    matches!(lhs.as_ref(), Expression::Binary { op: OpBinary::Mul, lhs, rhs, ..}
        if integer(lhs, 3) && size(rhs, input))
        && matches!(rhs.as_ref(), Expression::Binary { op: OpBinary::Mul, lhs, rhs, ..}
            if integer(lhs, 2) && bins(rhs, input))
}
