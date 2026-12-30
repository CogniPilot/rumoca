//! The result of a settled, isolated matrix publication is a Modelica
//! rank-two array. Its label is only a key within one simulation.

use super::*;

#[derive(Clone, Debug, Serialize, Deserialize)]
#[serde(try_from = "MatrixOutputWire")]
pub struct SolveMatrixOutput {
    label: String,
    name: String,
    program: ScalarProgramBlock,
    #[serde(skip)]
    shape: [u32; 2],
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct MatrixOutputWire {
    label: String,
    name: String,
    program: ScalarProgramBlock,
}

impl TryFrom<MatrixOutputWire> for SolveMatrixOutput {
    type Error = &'static str;

    fn try_from(wire: MatrixOutputWire) -> Result<Self, Self::Error> {
        Self::checked(wire.label, wire.name, wire.program)
    }
}

impl PartialEq for SolveMatrixOutput {
    fn eq(&self, other: &Self) -> bool {
        self.label == other.label
            && self.name == other.name
            && self.program.program_spans() == other.program.program_spans()
            && self.program.programs() == other.program.programs()
    }
}

impl SolveMatrixOutput {
    /// The sole result descriptor supplies both axes. No independent extent
    /// or allocation request is accepted from a source declaration or wire.
    pub fn checked(
        label: String,
        name: String,
        program: ScalarProgramBlock,
    ) -> Result<Self, &'static str> {
        if !Self::valid_label(&label)
            || name.is_empty()
            || !name.bytes().all(|b| (32..=126).contains(&b))
        {
            return Err("a matrix result requires a local label and a printable variable name");
        }
        let [ops] = program.programs() else {
            return Err("a matrix output requires one program");
        };
        let [
            ..,
            LinearOp::PureCall {
                site, dst_start, ..
            },
            LinearOp::StoreOutputRange {
                start,
                count,
                stride: 1,
            },
        ] = ops.as_slice()
        else {
            return Err("matrix output must return one complete typed invocation");
        };
        let [result] = site.outputs() else {
            return Err("matrix output requires exactly one result");
        };
        let &[rows, columns] = result.value_type().dimensions() else {
            return Err("matrix output must have rank two");
        };
        let width = program.stored_output_count();
        if !matches!(
            result.value_type().element_type(),
            SolveScalarType::Real { .. }
        ) || result.assertion_level().is_some()
            || rows == 0
            || columns == 0
            || site.output_scalar_count() != Some(width)
            || *count != width
            || start != dst_start
            || program.program_contiguous_output_range(0) != Some(0..width)
        {
            return Err("matrix output must store the complete Real matrix in order");
        }
        Ok(Self {
            label,
            name,
            program,
            shape: [rows, columns],
        })
    }

    fn valid_label(label: &str) -> bool {
        !matches!(label, "" | "." | "..")
            && label
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-' | b'.'))
    }

    pub fn label(&self) -> &str {
        &self.label
    }
    pub fn name(&self) -> &str {
        &self.name
    }
    pub fn program(&self) -> &ScalarProgramBlock {
        &self.program
    }
    pub fn shape(&self) -> [u32; 2] {
        self.shape
    }
}

pub(crate) fn validate_outputs(
    events: &SolveEventPartition,
) -> Result<(), SolveProblemShapeContractError> {
    // Every execution has a fixed maximum footprint, independent of how
    // many times a site activates. One owner can replace only its own value.
    let mut remaining = 64 * 1024 * 1024_usize;
    let mut labels = std::collections::BTreeSet::new();
    for action in &events.actions {
        let SolveEventActionKind::Matrix(output) = &action.kind else {
            continue;
        };
        let error = |detail| SolveProblemShapeContractError::MatrixOutput {
            detail,
            span: action.span,
        };
        if action.assertion_projection.is_some() || !labels.insert(output.label()) {
            return Err(error(
                "each matrix output requires one independent event owner",
            ));
        }
        remaining = output
            .program
            .stored_output_count()
            .checked_mul(size_of::<f64>())
            .and_then(|bytes| remaining.checked_sub(bytes))
            .ok_or_else(|| error("matrix outputs exceed the simulation's 64 MiB limit"))?;
    }
    Ok(())
}
