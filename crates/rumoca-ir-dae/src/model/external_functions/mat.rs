//! MAT interfaces proven from the checked MLS §12.9 declaration.
//! This classification confers no permission to perform file I/O.

use super::*;
use rumoca_core::ExtentConstraint;
use rumoca_core::foreign_read::{MatRead, ReadArgument, ReadElement};

/// The ordered external interface matched by an aggregate-owned body.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MatInterface {
    Read(MatRead),
    WriteRealMatrix,
}

pub(super) fn proven_interface(
    storage: &Storage,
    function: FunctionId<'_>,
    (purity, language, symbol, result): (FunctionPurity, ExternalLanguage, &VarName, Option<u32>),
    arguments: &[ExternalArgumentEntry],
) -> Option<MatInterface> {
    let Some(result) = result else {
        let read = MatRead::from_external(language.as_str(), symbol.as_str())?;
        return reader_matches(storage, function, read, arguments)
            .then_some(MatInterface::Read(read));
    };
    (language == ExternalLanguage::C
        && symbol.as_str() == "ModelicaIO_writeRealMatrix"
        && purity == FunctionPurity::Impure
        && writer_matches(storage, function, result, arguments))
    .then_some(MatInterface::WriteRealMatrix)
}

fn writer_matches(
    storage: &Storage,
    function: FunctionId<'_>,
    result: u32,
    arguments: &[ExternalArgumentEntry],
) -> bool {
    use ExternalArgumentEntry::Input;
    use ScalarType::{Boolean, Real, String};

    let entry = &storage.functions[function.index() as usize];
    let [
        Input(path),
        Input(name),
        Input(data),
        Input(rows),
        Input(cols),
        Input(append),
        Input(format),
    ] = arguments
    else {
        return false;
    };
    if entry.parameters.len() != 5 || entry.output_values.as_slice() != [result] {
        return false;
    }
    let success = &storage.value_types[entry.values[result as usize].value_type as usize];
    let inputs = [
        (*path, String, 0),
        (*name, String, 0),
        (*data, Real, 2),
        (*append, Boolean, 0),
        (*format, String, 0),
    ];
    success.is_scalar()
        && success.scalar_type() == Boolean
        && inputs.into_iter().enumerate().all(|(ordinal, (expr, element, rank))| {
            let ty = &storage.value_types[entry.parameters[ordinal] as usize];
            ty.scalar_type() == element && ty.rank() == rank
                && matches!(storage.expressions.nodes[expr as usize],
                    ExprNode::Coordinate(Coordinate::FunctionParameter { function: owner, ordinal: index })
                    if owner == function.index() && index as usize == ordinal)
        })
        && extent_matches(storage, *data, *rows, 0)
        && extent_matches(storage, *data, *cols, 1)
}

/// Fixed sizes may have folded to literals. For a descriptor, prove the
/// original parameter identity, even when each read has its own expression.
fn extent_matches(storage: &Storage, data: u32, extent: u32, axis: usize) -> bool {
    let arena = &storage.expressions;
    match &arena.nodes[extent as usize] {
        ExprNode::Literal(DaeLiteral::Integer(n)) => {
            let matrix = &storage.value_types[arena.value_types[data as usize] as usize];
            match matrix.runtime_axes() {
                Some(axes) => {
                    matches!(axes[axis], ExtentConstraint::Fixed(len) if i64::from(len) == *n)
                }
                None => i64::from(matrix.dimensions()[axis]) == *n,
            }
        }
        ExprNode::Builtin {
            builtin: crate::PureBuiltin::Size,
            operands,
        } => {
            let [array, dim] = arena.operands[operands.indices()] else {
                return false;
            };
            arena.nodes[array as usize] == arena.nodes[data as usize]
                && matches!(arena.nodes[dim as usize], ExprNode::Literal(DaeLiteral::Integer(n))
                    if usize::try_from(n) == Ok(axis + 1))
        }
        _ => false,
    }
}

fn reader_matches(
    storage: &Storage,
    function: FunctionId<'_>,
    read: MatRead,
    arguments: &[ExternalArgumentEntry],
) -> bool {
    let interface = read.interface();
    if arguments.len() != interface.len() {
        return false;
    }
    let values = &storage.functions[function.index() as usize].values;
    arguments.iter().zip(interface).all(|(argument, expected)| {
        let (type_id, element, rank) = match (*argument, *expected) {
            (ExternalArgumentEntry::Input(expression), ReadArgument::Input(element)) => (
                storage.expressions.value_types[expression as usize],
                element,
                0,
            ),
            (ExternalArgumentEntry::Output(value), ReadArgument::Output(element, rank)) => {
                (values[value as usize].value_type, element, rank)
            }
            _ => return false,
        };
        let value_type = &storage.value_types[type_id as usize];
        let element = match element {
            ReadElement::String => ScalarType::String,
            ReadElement::Integer => ScalarType::Integer,
            ReadElement::Real => ScalarType::Real,
            ReadElement::Boolean => ScalarType::Boolean,
            ReadElement::Enumeration(_) => return false,
        };
        value_type.scalar_type() == element
            && value_type.rank() == rank
            && (!matches!(expected, ReadArgument::Output(..))
                || read != MatRead::MatrixSizes
                || value_type.dimensions() == [2])
    })
}
