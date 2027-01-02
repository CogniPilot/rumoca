//! Translate a checked update's subscripts into candidate values for one
//! output element. Candidate order matters when a slice repeats an index.

use super::TypedRow;
use rumoca_ir_solve::{Reg, TensorIndex, TensorUpdateSubscript};

struct Candidate {
    element: usize,
    guard: Option<String>,
}

impl TypedRow<'_, '_> {
    pub(super) fn update(
        &mut self,
        dst_start: Reg,
        base_start: Reg,
        value_start: Reg,
        dimensions: &[u32],
        subscripts: &[TensorUpdateSubscript],
        lanes: usize,
    ) -> Result<(), minijinja::Error> {
        let count = dimensions
            .iter()
            .fold(1usize, |count, extent| count * *extent as usize);
        for element in 0..count {
            let candidates = self.update_candidates(dimensions, subscripts, count, element)?;
            for lane in 0..lanes {
                let offset = (element * lanes + lane) as Reg;
                let mut selected = self.read(base_start + offset, "tensor-update base register")?;
                // Fold from the tail so the first matching candidate remains outermost.
                for candidate in candidates.iter().rev() {
                    let value = self.read(
                        value_start + (candidate.element * lanes + lane) as Reg,
                        "tensor-update value register",
                    )?;
                    selected = match &candidate.guard {
                        Some(guard) => self.dialect.render_select(guard.clone(), value, selected),
                        None => value,
                    };
                }
                self.write(
                    dst_start + offset,
                    "tensor-update destination register",
                    selected,
                )?;
            }
        }
        Ok(())
    }

    fn update_candidates(
        &self,
        dimensions: &[u32],
        subscripts: &[TensorUpdateSubscript],
        count: usize,
        element: usize,
    ) -> Result<Vec<Candidate>, minijinja::Error> {
        let mut states = vec![Candidate {
            element: 0,
            guard: None,
        }];
        let mut stride = count;
        for (&extent, subscript) in dimensions.iter().zip(subscripts) {
            stride /= extent as usize;
            let coordinate = (element / stride) % extent as usize;
            match subscript {
                TensorUpdateSubscript::Whole => {
                    for state in &mut states {
                        state.element = state.element * extent as usize + coordinate;
                    }
                }
                TensorUpdateSubscript::Index(TensorIndex::Constant(selected)) => {
                    if *selected as usize != coordinate {
                        states.clear();
                        break;
                    }
                }
                TensorUpdateSubscript::Index(TensorIndex::Runtime(register)) => {
                    let test =
                        self.index_guard(*register, coordinate, "tensor-update index register")?;
                    for state in &mut states {
                        state.guard = Some(self.and_guard(state.guard.take(), test.clone())?);
                    }
                }
                TensorUpdateSubscript::Slice { start, dimensions } => {
                    let width = dimensions
                        .iter()
                        .fold(1usize, |count, extent| count * *extent as usize);
                    self.expand_slice(&mut states, *start, width, coordinate)?;
                }
            }
        }
        Ok(states)
    }

    fn expand_slice(
        &self,
        states: &mut Vec<Candidate>,
        start: Reg,
        width: usize,
        coordinate: usize,
    ) -> Result<(), minijinja::Error> {
        for prior in std::mem::take(states) {
            for offset in 0..width {
                let test = self.index_guard(
                    start + offset as Reg,
                    coordinate,
                    "tensor-update slice register",
                )?;
                states.push(Candidate {
                    element: prior.element * width + offset,
                    guard: Some(self.and_guard(prior.guard.clone(), test)?),
                });
            }
        }
        Ok(())
    }

    fn index_guard(
        &self,
        index: Reg,
        coordinate: usize,
        context: &'static str,
    ) -> Result<String, minijinja::Error> {
        let lhs = self.read(index, context)?;
        let rhs = self.dialect.format_const((coordinate + 1).to_string());
        self.dialect.render_compare("Eq", lhs, rhs)
    }

    fn and_guard(
        &self,
        previous: Option<String>,
        test: String,
    ) -> Result<String, minijinja::Error> {
        match previous {
            Some(previous) => self.dialect.render_binary("And", previous, test),
            None => Ok(test),
        }
    }
}
