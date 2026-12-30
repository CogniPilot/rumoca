//! Declaration proofs for external I/O calls. An exact interface does not
//! admit an operation into the catalog of executable bodies.

use super::*;
use rumoca_core::foreign_read::{FULL_PATH_NAME, MatRead};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum IoInterface {
    ReadMatrix(MatRead),
    WriteRealMatrix,
    ReadLine,
    FullPathName,
    Print,
    FileStatus,
    CloseFile,
    RemoveFile,
    SkipWhiteSpace,
    ScanInteger,
    ScanReal,
    ScanString,
    ScanIdentifier,
}

impl IoInterface {
    /// A direct event call with an empty destination can become a terminal
    /// action before an external function body is built.
    pub const PRINT_SYMBOL: &str = "ModelicaInternal_print";
}

impl<'dae> Events<'_, 'dae> {
    /// Retain statement order before the algorithm's scalar definitions
    /// become independent B.1c owners. The invocation and the receiver
    /// reference the very same call, including on wire replay.
    pub fn retain_initial_writer(
        &mut self,
        trigger: ConditionId<'dae>,
        guard: ConditionId<'dae>,
        call: ExprId<'dae>,
        at: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        if trigger != guard
            || !matches!(
                self.storage
                    .conditions
                    .get(trigger.index() as usize)
                    .and_then(|c| c.node.as_ref()),
                Some(crate::conditions::ConditionNode::Initial)
            )
        {
            return Ok(());
        }
        let Some(ExprNode::Call { function, .. }) =
            self.storage.expressions.nodes.get(call.index() as usize)
        else {
            return Ok(());
        };
        let interface = self.storage.functions[*function as usize]
            .definition
            .as_ref()
            .and_then(FunctionBodyEntry::external)
            .and_then(|external| external.io_interface);
        if interface == Some(IoInterface::WriteRealMatrix) {
            let provenance = self.storage.expr_provenance(call, at)?;
            self.invoke(trigger, guard, call, provenance)?;
        }
        Ok(())
    }
}

pub(super) fn proven_interface(
    storage: &Storage,
    function: FunctionId<'_>,
    (purity, language, symbol, result): (FunctionPurity, ExternalLanguage, &VarName, Option<u32>),
    arguments: &[ExternalArgumentEntry],
    result_enumeration: Option<&EnumerationDeclaration>,
) -> Option<IoInterface> {
    if language != ExternalLanguage::C {
        return None;
    }
    if let Some(read) = MatRead::from_external(language.as_str(), symbol.as_str()) {
        return (result.is_none() && mat::reader_matches(storage, function, read, arguments))
            .then_some(IoInterface::ReadMatrix(read));
    }
    match purity {
        FunctionPurity::Impure if symbol.as_str() == "ModelicaIO_writeRealMatrix" => {
            mat::writer_matches(storage, function, result?, arguments)
                .then_some(IoInterface::WriteRealMatrix)
        }
        FunctionPurity::Impure => file(
            storage,
            function,
            symbol.as_str(),
            result,
            arguments,
            result_enumeration,
        ),
        FunctionPurity::Pure => scanner(storage, function, symbol.as_str(), result, arguments),
    }
}

/// Require the actual parameter at each position. An arbitrary expression
/// of the same type can change what gets scanned or which matrix gets written.
pub(super) fn direct_inputs(
    storage: &Storage,
    function: FunctionId<'_>,
    inputs: &[(u32, ScalarType, usize)],
) -> bool {
    let entry = &storage.functions[function.index() as usize];
    entry.parameters.len() == inputs.len()
        && inputs.iter().enumerate().all(|(ordinal, &(expr, element, rank))| {
            let ty = &storage.value_types[entry.parameters[ordinal] as usize];
            ty.scalar_type() == element && ty.rank() == rank
                && matches!(storage.expressions.nodes[expr as usize],
                    ExprNode::Coordinate(Coordinate::FunctionParameter { function: owner, ordinal: index })
                    if owner == function.index() && index as usize == ordinal)
        })
}

/// Match every declared output in Modelica order, including any supplied
/// through the external return form. A caller can omit a receiver.
pub(super) fn scalar_outputs(
    storage: &Storage,
    function: FunctionId<'_>,
    outputs: &[(u32, ScalarType)],
) -> bool {
    let entry = &storage.functions[function.index() as usize];
    entry.output_values.len() == outputs.len()
        && entry
            .output_values
            .iter()
            .zip(outputs)
            .all(|(&ordinal, &(value, kind))| {
                let ty = &storage.value_types[entry.values[ordinal as usize].value_type as usize];
                ordinal == value && ty.is_scalar() && ty.scalar_type() == kind
            })
}

fn file(
    storage: &Storage,
    function: FunctionId<'_>,
    symbol: &str,
    result: Option<u32>,
    arguments: &[ExternalArgumentEntry],
    result_enumeration: Option<&EnumerationDeclaration>,
) -> Option<IoInterface> {
    use ExternalArgumentEntry::{Input, Output};
    use ScalarType::{Boolean, Integer, String};
    match (symbol, result, arguments) {
        (FULL_PATH_NAME, Some(full), [Input(path)]) => {
            (direct_inputs(storage, function, &[(*path, String, 0)])
                && scalar_outputs(storage, function, &[(full, String)]))
            .then_some(IoInterface::FullPathName)
        }
        (IoInterface::PRINT_SYMBOL, None, [Input(message), Input(path)]) => {
            (direct_inputs(
                storage,
                function,
                &[(*message, String, 0), (*path, String, 0)],
            ) && scalar_outputs(storage, function, &[]))
            .then_some(IoInterface::Print)
        }
        ("ModelicaInternal_stat", Some(status), [Input(path)]) => (result_enumeration?.literals
            == ["NoFile", "RegularFile", "Directory", "SpecialFile"]
            && direct_inputs(storage, function, &[(*path, String, 0)])
            && scalar_outputs(storage, function, &[(status, ScalarType::Enumeration)]))
        .then_some(IoInterface::FileStatus),
        ("ModelicaInternal_readLine", Some(text), [Input(path), Input(line), Output(eof)]) => {
            (direct_inputs(
                storage,
                function,
                &[(*path, String, 0), (*line, Integer, 0)],
            ) && scalar_outputs(storage, function, &[(text, String), (*eof, Boolean)]))
            .then_some(IoInterface::ReadLine)
        }
        (_, None, [Input(path)]) => {
            let operation = match symbol {
                "ModelicaStreams_closeFile" => IoInterface::CloseFile,
                "ModelicaInternal_removeFile" => IoInterface::RemoveFile,
                _ => return None,
            };
            (direct_inputs(storage, function, &[(*path, String, 0)])
                && scalar_outputs(storage, function, &[]))
            .then_some(operation)
        }
        _ => None,
    }
}

fn scanner(
    storage: &Storage,
    function: FunctionId<'_>,
    symbol: &str,
    result: Option<u32>,
    arguments: &[ExternalArgumentEntry],
) -> Option<IoInterface> {
    use ExternalArgumentEntry::{Input, Output};
    use ScalarType::{Boolean, Integer, Real, String};
    let [Input(text), Input(start), tail @ ..] = arguments else {
        return None;
    };
    let inputs = [(*text, String, 0), (*start, Integer, 0)];
    let (kind, token) = match symbol {
        "ModelicaStrings_skipWhiteSpace" => {
            let next = result?;
            return (tail.is_empty()
                && scalar_outputs(storage, function, &[(next, Integer)])
                && direct_inputs(storage, function, &inputs))
            .then_some(IoInterface::SkipWhiteSpace);
        }
        "ModelicaStrings_scanInteger" => (IoInterface::ScanInteger, Integer),
        "ModelicaStrings_scanReal" => (IoInterface::ScanReal, Real),
        "ModelicaStrings_scanString" => (IoInterface::ScanString, String),
        "ModelicaStrings_scanIdentifier" => (IoInterface::ScanIdentifier, String),
        _ => return None,
    };
    let (next, value) = match tail {
        [Output(next), Output(value)]
            if token == String && direct_inputs(storage, function, &inputs) =>
        {
            (*next, *value)
        }
        [Input(unsigned), Output(next), Output(value)]
            if token != String
                && direct_inputs(
                    storage,
                    function,
                    &[inputs[0], inputs[1], (*unsigned, Boolean, 0)],
                ) =>
        {
            (*next, *value)
        }
        _ => return None,
    };
    (result.is_none() && scalar_outputs(storage, function, &[(next, Integer), (value, token)]))
        .then_some(kind)
}
