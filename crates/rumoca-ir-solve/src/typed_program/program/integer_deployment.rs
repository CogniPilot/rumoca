//! Physical Integer widths for a typed body under its entered intervals.

use serde::{Deserialize, Serialize};

use super::register_uses::RegisterUses;
use super::{SolveBinaryOperator, SolveIntegerIntervals, SolveOperation as Op, SolveRegisterId};
use crate::SolveIntegerInterval;

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum SolveIntegerDeployment {
    /// Use 64-bit cells and arithmetic.
    #[default]
    Wide,
    /// Admit 32-bit cells and arithmetic with range proofs.
    Word,
    /// Also admit 8- and 16-bit tensor cells.
    Compact,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SolveIntegerWidth {
    I8,
    I16,
    I32,
    I64,
}

impl SolveIntegerWidth {
    const fn contains(self, interval: SolveIntegerInterval) -> bool {
        let (min, max) = match self {
            Self::I8 => (i8::MIN as i64, i8::MAX as i64),
            Self::I16 => (i16::MIN as i64, i16::MAX as i64),
            Self::I32 => (i32::MIN as i64, i32::MAX as i64),
            Self::I64 => (i64::MIN, i64::MAX),
        };
        interval.within(min, max)
    }
}

/// Storage choices for private, element-addressed Integer tensors. All value
/// types, call/region signatures, and output slots retain their logical types.
#[derive(Debug, Default, Clone, PartialEq, Eq, Serialize)]
#[serde(transparent)]
pub struct SolveIntegerFrame(std::collections::BTreeMap<usize, SolveIntegerWidth>);

impl SolveIntegerFrame {
    #[must_use]
    pub fn tensor_width(&self, register: SolveRegisterId) -> Option<SolveIntegerWidth> {
        self.0.get(&register.index()).copied()
    }
}

impl SolveIntegerIntervals<'_> {
    /// Issued width of an Integer binary kernel whose original overflow and
    /// division checks are all discharged. A missing width retains checked
    /// arithmetic. A wide operand is relevant even for a narrow result (for
    /// example, subtracting nearby large indices).
    #[must_use]
    pub fn integer_binary_width(
        self,
        operation: usize,
        deployment: SolveIntegerDeployment,
    ) -> Option<SolveIntegerWidth> {
        use SolveBinaryOperator as Binary;
        let Op::Binary {
            operator: Binary::Add | Binary::Subtract | Binary::Multiply | Binary::IntegerQuotient,
            destination,
            lhs,
            rhs,
        } = self.body.operations().get(operation)?.operation()
        else {
            return None;
        };
        let result = self.register(*destination)?;
        let lhs = self.register(*lhs)?;
        let rhs = self.register(*rhs)?;
        let can_use_i32 = [lhs, rhs, result]
            .into_iter()
            .all(|interval| SolveIntegerWidth::I32.contains(interval));
        if deployment == SolveIntegerDeployment::Wide || !can_use_i32 {
            Some(SolveIntegerWidth::I64)
        } else {
            Some(SolveIntegerWidth::I32)
        }
    }

    /// Issue narrower cells only when the complete lifetime of a private
    /// tensor uses typed element reads. No alias, byte copy or region/call
    /// argument can observe the chosen cell representation.
    #[must_use]
    pub fn integer_frame(self, deployment: SolveIntegerDeployment) -> SolveIntegerFrame {
        let widths = match deployment {
            SolveIntegerDeployment::Wide => return SolveIntegerFrame::default(),
            SolveIntegerDeployment::Word => &[SolveIntegerWidth::I32][..],
            SolveIntegerDeployment::Compact => &[
                SolveIntegerWidth::I8,
                SolveIntegerWidth::I16,
                SolveIntegerWidth::I32,
            ],
        };
        let program = self.body;
        let mut uses = None;
        let cells = program.operations().iter().filter_map(|issued| {
            let (destination, elements) = match issued.operation() {
                Op::Fill { destination, value } => (*destination, std::slice::from_ref(value)),
                Op::ConstructAggregate {
                    destination,
                    elements,
                } => (*destination, &**elements),
                _ => return None,
            };
            let interval = self.element_bounds(elements)?;
            let width = widths.iter().copied().find(|w| w.contains(interval))?;
            let uses = uses.get_or_insert_with(|| RegisterUses::for_program(program));
            let readers = uses.readers(destination);
            let private = !readers.is_empty()
                && readers
                    .iter()
                    .all(|&reader| match program.operations()[reader].operation() {
                        Op::ProjectElement { aggregate, .. }
                        | Op::ProjectElementDynamic { aggregate, .. }
                        | Op::SelectElement { aggregate, .. } => *aggregate == destination,
                        _ => false,
                    });
            private.then_some((destination.index(), width))
        });
        SolveIntegerFrame(cells.collect())
    }

    fn element_bounds(self, elements: &[SolveRegisterId]) -> Option<SolveIntegerInterval> {
        let bound = |element: SolveRegisterId| {
            let value_type = &self.body.register_types()[element.index()];
            if value_type.scalar_count() != 1 {
                return None;
            }
            self.register(element)
        };
        let (&first, rest) = elements.split_first()?;
        rest.iter().try_fold(bound(first)?, |bounds, &element| {
            Some(bounds.hull(bound(element)?))
        })
    }
}
