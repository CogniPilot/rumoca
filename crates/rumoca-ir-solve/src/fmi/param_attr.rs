//! Parameter-dependent attributes of an FMI component (the layered standard
//! prototype `com.yacoda.fmi-ls-param-attr`).
//!
//! In Modelica `min`, `max`, `nominal` and `start` are parameter expressions.
//! FMI 3.0 only has literals for them. The layered standard names, per target
//! variable, an *attribute variable* that holds the value: the parameter
//! itself where the attribute is one (`h(min = h_b)`), a calculated parameter
//! that the FMU computes where it is an expression of parameters, and a
//! constant where an array has a different constant per element. Everything
//! else stays a literal. `Start` is given for targets with
//! `initial = "approx"` only.

use crate::{ScalarProgramBlock, SolveVariableValueKind};

use super::{FmiCausality, FmiInitial, FmiVariability, FmiVariable};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FmiAttributeKind {
    Min,
    Max,
    Nominal,
    Start,
}

impl FmiAttributeKind {
    /// The element name in the annotation, and the attribute's literal name.
    #[must_use]
    pub const fn names(self) -> (&'static str, &'static str) {
        match self {
            Self::Min => ("Min", "min"),
            Self::Max => ("Max", "max"),
            Self::Nominal => ("Nominal", "nominal"),
            Self::Start => ("Start", "start"),
        }
    }
}

/// One attribute given by an expression, as the lowering issued it.
#[derive(Clone, Debug)]
pub struct FmiAttributeInput {
    /// The DAE name of the target variable.
    pub target: String,
    pub kind: FmiAttributeKind,
    /// The DAE name of the parameter, where the expression is one.
    pub parameter: Option<String>,
    /// The expression's scalars in the attribute programs' outputs: one
    /// (for all elements) or one per element of the target.
    pub first_output: usize,
    pub scalar_count: usize,
    /// Whether the expression reads parameters; otherwise it is constant.
    pub reads_parameters: bool,
}

/// Where the value of a resolved attribute comes from.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FmiAttributeSource {
    /// A parameter, calculated parameter or constant of the component, by
    /// variable index.
    Variable(usize),
    /// A calculated parameter the FMU computes with the attribute programs.
    Calculated,
    /// A constant per element of an array target.
    Constant,
}

/// An attribute that needs an attribute variable.
#[derive(Clone, Debug)]
pub struct FmiAttribute {
    /// The target variable, by index of the component's variables.
    pub target: usize,
    pub kind: FmiAttributeKind,
    pub source: FmiAttributeSource,
    pub first_output: usize,
    pub scalar_count: usize,
}

/// The attribute programs and the attributes that need attribute variables.
#[derive(Clone, Debug, Default)]
pub struct FmiParameterAttributes {
    inputs: Vec<FmiAttributeInput>,
    programs: ScalarProgramBlock,
    attributes: Vec<FmiAttribute>,
}

impl FmiParameterAttributes {
    #[must_use]
    pub fn new(inputs: Vec<FmiAttributeInput>, programs: ScalarProgramBlock) -> Self {
        Self {
            inputs,
            programs,
            attributes: Vec::new(),
        }
    }

    /// Decide, against the component's FMI variables, which attributes need
    /// an attribute variable and of which kind.
    pub(super) fn resolve(mut self, variables: &[FmiVariable]) -> Self {
        let index = |name: &str| {
            variables
                .iter()
                .position(|variable| variable.name() == name)
        };
        self.attributes = self
            .inputs
            .iter()
            .filter_map(|input| {
                let target = index(&input.target)?;
                let variable = &variables[target];
                if variable.value_kind() != SolveVariableValueKind::Real
                    || (input.kind == FmiAttributeKind::Start
                        && variable.initial() != Some(FmiInitial::Approx))
                {
                    return None;
                }
                let parameter = input.parameter.as_deref().and_then(index).filter(|&p| {
                    let candidate = &variables[p];
                    (matches!(
                        candidate.causality(),
                        FmiCausality::Parameter | FmiCausality::CalculatedParameter
                    ) || candidate.variability() == FmiVariability::Constant)
                        && candidate.value_kind() == SolveVariableValueKind::Real
                        && (candidate.scalar_count() == 1
                            || candidate.scalar_count() == variable.scalar_count())
                });
                let source = match parameter {
                    Some(p) => FmiAttributeSource::Variable(p),
                    None if input.reads_parameters => FmiAttributeSource::Calculated,
                    // A constant: a literal unless an array has different
                    // values per element.
                    None if !uniform(literal(variable, input.kind)?) => {
                        FmiAttributeSource::Constant
                    }
                    None => return None,
                };
                Some(FmiAttribute {
                    target,
                    kind: input.kind,
                    source,
                    first_output: input.first_output,
                    scalar_count: input.scalar_count,
                })
            })
            .collect();
        self
    }

    /// The programs computing all expression attributes, for the calculated
    /// ones.
    #[must_use]
    pub const fn programs(&self) -> &ScalarProgramBlock {
        &self.programs
    }

    /// The attributes that need an attribute variable.
    #[must_use]
    pub fn attributes(&self) -> &[FmiAttribute] {
        &self.attributes
    }
}

/// The values of an attribute of `variable` for the parameters' start values.
#[must_use]
pub fn literal(variable: &FmiVariable, kind: FmiAttributeKind) -> Option<Vec<f64>> {
    let values = match kind {
        FmiAttributeKind::Min => variable.minimum(),
        FmiAttributeKind::Max => variable.maximum(),
        FmiAttributeKind::Nominal => variable.nominal(),
        FmiAttributeKind::Start => variable.start(),
    }?;
    (0..values.len()).map(|index| values.value(index)).collect()
}

fn uniform(values: Vec<f64>) -> bool {
    values
        .windows(2)
        .all(|pair| pair[0].to_bits() == pair[1].to_bits())
}
