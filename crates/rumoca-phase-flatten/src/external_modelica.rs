//! Compiler-owned Modelica implementations of foreign declarations (FLAT-C09).

use rumoca_core::{
    BuiltinFunction, ComponentRefPart, ComponentReference, DefId, Expression, Function,
    FunctionParam, Literal, OpBinary, Statement, Subscript,
};
use rumoca_ir_ast as ast;

/// A compiler-private package. A bare dollar is not a Modelica identifier.
pub const FFT_PACKAGE: &str = "$RumocaFFT";

/// The declaration that needs the library available during resolution.
/// Binding itself requires the resolved interface below.
pub fn needs_fft(class: &ast::ClassDef) -> bool {
    class.pure
        && class.purity_declared
        && class.external.as_ref().is_some_and(|ext| {
            ext.language.as_deref().unwrap_or("C") == "C"
                && ext
                    .function_name
                    .as_ref()
                    .is_some_and(|token| token.text.as_ref() == "ModelicaFFT_kiss_fftr")
        })
}

/// Retain the implementation in the same source closure as the external.
pub fn implementation(tree: &ast::ClassTree, class: &ast::ClassDef) -> Option<DefId> {
    if !needs_fft(class) {
        return None;
    }
    tree.definitions
        .classes
        .get(FFT_PACKAGE)?
        .classes
        .get("amplitudesAndPhases")?
        .def_id
}

pub(crate) fn bind(
    function: &mut Function,
    tree: &ast::ClassTree,
    index: &ast::ClassDefIndex<'_>,
    class: &ast::ClassDef,
) {
    let Some(target) = implementation(tree, class) else {
        return;
    };
    let Some(call) = fft_call(function, tree, index, class, target) else {
        return;
    };
    function.external = None;
    function.locals.clear();
    function.body.push(call);
}

fn fft_call(
    function: &Function,
    tree: &ast::ClassTree,
    index: &ast::ClassDefIndex<'_>,
    class: &ast::ClassDef,
    target: DefId,
) -> Option<Statement> {
    let ([input], [work], [status, amplitudes, phases]) = (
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
        || !class
            .components
            .values()
            .any(|c| c.is_protected && c.def_id == work.def_id)
        || ![input, work, amplitudes, phases].iter().all(|param| {
            param.effective_type.canonical_type() == tree.type_table.real()
                && param.dimensions().len() == 1
        })
        || !matches!(input.shape_expr.as_slice(), [Subscript::Colon { .. }])
        || ![work, status, amplitudes, phases]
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
        || !standard_linkage(external)
    {
        return None;
    }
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
        args: vec![u.clone()],
        outputs,
        span: function.span,
    })
}

fn standard_linkage(external: &rumoca_core::ExternalFunction) -> bool {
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
        matches!(
            (name.as_str(), value.as_str()),
            ("Library", "ModelicaExternalC")
                | ("Include", "#include \"ModelicaFFT.h\"")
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
