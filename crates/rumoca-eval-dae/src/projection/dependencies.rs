//! Ordered semantic occurrences with a membership-only index.
mod blocks;

use crate::projection::{HashMap, HashSet};
pub(super) use blocks::ReplayPlans;
use std::sync::Arc;

use super::{FunctionParameterDependency, visited};

type Dependency = FunctionParameterDependency;

const MAX_PARAMETERS: usize = 64;
const MAX_WORDS: usize = 16_384;

#[derive(Debug, Default)]
pub(super) struct OrderedDependencies {
    values: Vec<FunctionParameterDependency>,
    scalars: Vec<[visited::Scalars; 2]>,
    words: usize,
    sparse: HashSet<Dependency>,
    chunks: HashMap<*const Dependency, Arc<[Dependency]>>,
}

impl OrderedDependencies {
    pub(super) fn insert(&mut self, dependency: &FunctionParameterDependency) {
        if self
            .first_scalar(dependency)
            .unwrap_or_else(|| self.sparse.insert(dependency.clone()))
        {
            self.values.push(dependency.clone());
        }
    }

    // Parameter and activation select separate sets. Fields and sparse
    // addresses keep their complete keys, including after dense growth.
    fn first_scalar(&mut self, dependency: &Dependency) -> Option<bool> {
        let Dependency::Scalar {
            activation,
            parameter,
            scalar,
        } = *dependency
        else {
            return None;
        };
        let index = parameter as usize;
        if index >= MAX_PARAMETERS {
            return None;
        }
        if index >= self.scalars.len() {
            self.scalars.resize_with(index + 1, Default::default);
        }
        visited::insert_bits(
            &mut self.scalars[index][activation.index()],
            scalar,
            &mut self.words,
            MAX_WORDS,
            0,
        )
    }

    /// Keep the immutable slice alive for this capture. Its first replay
    /// inserted every key in order, so a repeat cannot add a dependency.
    pub(super) fn insert_completed(&mut self, values: &Arc<[Dependency]>, plans: &ReplayPlans) {
        if values.len() >= 64 {
            let key = values.as_ptr();
            if self.chunks.contains_key(&key) {
                return;
            }
            self.chunks.insert(key, Arc::clone(values));
            if plans.replay(values, self) {
                return;
            }
        }
        for value in values.iter() {
            self.insert(value);
        }
    }

    #[cfg(test)]
    pub(super) fn values(&self) -> &[FunctionParameterDependency] {
        &self.values
    }

    pub(super) fn into_values(self) -> Vec<FunctionParameterDependency> {
        self.values
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn full_identity_and_first_occurrence_order_match_independent_dense_oracle() {
        let a = FunctionParameterDependency::Scalar {
            activation: crate::projection::Activation::Guaranteed,
            parameter: 0,
            scalar: 11,
        };
        let b = FunctionParameterDependency::Scalar {
            activation: crate::projection::Activation::Guaranteed,
            parameter: 1,
            scalar: 11,
        };
        let c = FunctionParameterDependency::RecordField {
            activation: crate::projection::Activation::Guaranteed,
            parameter: 0,
            field: crate::projection::FieldPath::Field(0),
            scalar: 11,
        };
        let d = FunctionParameterDependency::RecordField {
            activation: crate::projection::Activation::Guaranteed,
            parameter: 0,
            field: crate::projection::FieldPath::Field(1),
            scalar: 11,
        };
        let e = FunctionParameterDependency::Scalar {
            activation: crate::projection::Activation::Guaranteed,
            parameter: 0,
            scalar: 12,
        };
        let sequence = [
            c.clone(),
            a.clone(),
            c,
            b.clone(),
            d.clone(),
            a,
            e.clone(),
            d,
            b,
            e,
        ];
        let mut expected = Vec::new();
        let mut actual = OrderedDependencies::default();
        for key in sequence {
            if !expected.contains(&key) {
                expected.push(key.clone());
            }
            actual.insert(&key);
        }
        assert_eq!(actual.values(), expected);
        assert_eq!(actual.into_values(), expected);
    }

    #[test]
    fn chunk_replay_preserves_activation_parameter_and_sparse_cutover() {
        use crate::projection::Activation::{Conditional, Guaranteed};
        let scalar = |activation, parameter, scalar| Dependency::Scalar {
            activation,
            parameter,
            scalar,
        };
        let chunk: Arc<[_]> = (0..=1024).map(|i| scalar(Guaranteed, 0, i)).collect();
        let mut expected = vec![
            scalar(Guaranteed, 0, 1024),
            scalar(Conditional, 0, 0),
            scalar(Guaranteed, 1, 0),
            scalar(Guaranteed, u32::MAX, usize::MAX),
        ];
        let mut actual = OrderedDependencies::default();
        for key in &expected {
            actual.insert(key);
        }
        let plans = ReplayPlans::default();
        actual.insert_completed(&chunk, &plans);
        actual.insert_completed(&chunk, &plans);
        actual.insert_completed(&Arc::from(chunk.to_vec()), &plans);
        expected.extend_from_slice(&chunk[..1024]);
        assert_eq!(actual.chunks.len(), 2);
        assert_eq!(actual.into_values(), expected);
    }

    #[test]
    fn full_14400_capture_retains_order_after_reversed_duplicates() {
        let mut actual = OrderedDependencies::default();
        for scalar in 0..14400 {
            actual.insert(&FunctionParameterDependency::Scalar {
                activation: crate::projection::Activation::Guaranteed,
                parameter: 0,
                scalar,
            });
        }
        for scalar in (0..14400).rev() {
            actual.insert(&FunctionParameterDependency::Scalar {
                activation: crate::projection::Activation::Guaranteed,
                parameter: 0,
                scalar,
            });
        }
        let expected = (0..14400)
            .map(|scalar| FunctionParameterDependency::Scalar {
                activation: crate::projection::Activation::Guaranteed,
                parameter: 0,
                scalar,
            })
            .collect::<Vec<_>>();
        assert_eq!(actual.into_values(), expected);
        assert!(OrderedDependencies::default().into_values().is_empty());
    }
}
