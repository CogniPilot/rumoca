//! The fmi-ls-dae DAE mode of one FMI component.
//!
//! fmi-ls-dae 1.0.0-alpha.1 exposes a semi-explicit index-1 DAE: the FMU
//! computes `der(x) = f_der(x, a, u, p, t)` and returns the residuals
//! `0 = f_res(x, a, u, p, t)`, while the importer sets the algebraic
//! variables `a`. The initialization in DAE mode (fmi-ls-dae #72) exposes
//! `0 = f_ires(a_init, x_exact, u, p, t0)`: the residuals and the initial
//! equations.
//!
//! Each residual is one checked DAE owner: a continuous equation whose
//! rows the structural matching assigned to algebraic unknowns, or an initial
//! equation. It keeps the owner's tensor shape and source span. Its program
//! reads the algebraic variables from solver Y and substitutes each state
//! derivative by its matched definition, so it depends on `x`, `a`, `u`, `p`
//! and `t` only.

use std::fmt;
use std::sync::Arc;

use rumoca_core::Span;

use super::dae_dependencies::{FmiDaeDependencies, FmiDaeReads, Knowns};
use crate::ScalarProgramBlock;
use crate::SolveVariableStorageRole as Role;

/// One residual of the DAE mode: one checked DAE owner.
#[derive(Clone, Debug, PartialEq)]
pub struct FmiDaeResidual {
    /// Row-major dimensions of the owner; empty for a scalar equation.
    pub dimensions: Vec<usize>,
    /// Ordinal of the first scalar of this residual in the programs' outputs.
    pub first_output: usize,
    /// Number of scalars, the product of `dimensions`.
    pub scalar_count: usize,
    /// Source span of the equation that owns the residual.
    pub span: Span,
    /// The knowns the residual depends on; resolved when the mode is
    /// attached to its component. `None` where they are not derivable.
    pub dependencies: Option<FmiDaeDependencies>,
}

/// The DAE mode of one FMI component.
///
/// One block of programs stores every residual scalar densely, owner after
/// owner: first the residuals of Continuous-Time Mode, then the initial
/// equations. The initial residuals are the whole block.
#[derive(Clone, Debug)]
pub struct FmiDaeMode {
    owners: Vec<FmiDaeResidual>,
    /// The number of leading owners that are residuals; the others are
    /// initial equations.
    residual_owners: usize,
    programs: ScalarProgramBlock,
    /// The solver Y and parameter scalar counts of the storage layout the
    /// mode was lowered for.
    layout: (usize, usize),
    /// What each output of `programs` reads.
    reads: Option<Vec<FmiDaeReads>>,
    /// What each state derivative scalar reads, by solver Y slot of its
    /// state; issued by the lowering.
    derivative_reads: Option<Vec<FmiDaeReads>>,
    /// Per state, as an index of the component's variables: the knowns its
    /// derivative depends on; resolved when the mode is attached.
    derivative_dependencies: Vec<(usize, Option<FmiDaeDependencies>)>,
    /// Names of the DAE variables that are the algebraic variables `a`.
    algebraic_names: Vec<String>,
    /// The algebraic variables, as indices of the component's variables;
    /// resolved when the mode is attached to its component.
    algebraic_variables: Vec<usize>,
    /// The initial algebraic variables `a_init`: the states with
    /// `initial = "approx"` and the algebraic variables, as indices of the
    /// component's variables; resolved when the mode is attached.
    initial_algebraic_variables: Vec<usize>,
    /// The parameter-dependent attributes of the component's variables
    /// (com.yacoda.fmi-ls-param-attr), exported by the same target.
    parameter_attributes: super::FmiParameterAttributes,
}

impl FmiDaeMode {
    /// Pair the owners (residuals first, `residual_owners` of them) with
    /// their programs, lowered for a storage `layout` of that many solver Y
    /// and parameter scalars. The owners must tile the programs' dense
    /// outputs.
    pub fn construct(
        owners: Vec<FmiDaeResidual>,
        residual_owners: usize,
        programs: ScalarProgramBlock,
        algebraic_names: Vec<String>,
        layout: (usize, usize),
    ) -> Result<Self, FmiDaeModeError> {
        let mut next = 0usize;
        for owner in &owners {
            if owner.first_output != next
                || owner.scalar_count != owner.dimensions.iter().product::<usize>()
            {
                return Err(FmiDaeModeError::new(
                    "fmi-ls-dae residual owners do not tile their program outputs",
                ));
            }
            next += owner.scalar_count;
        }
        if programs.output_count() != next || residual_owners > owners.len() {
            return Err(FmiDaeModeError::new(format!(
                "fmi-ls-dae residual programs store {} scalars, their owners {next}",
                programs.output_count()
            )));
        }
        Ok(Self {
            owners,
            residual_owners,
            layout,
            reads: FmiDaeReads::of_block(&programs),
            derivative_reads: None,
            derivative_dependencies: Vec::new(),
            programs,
            algebraic_names,
            algebraic_variables: Vec::new(),
            initial_algebraic_variables: Vec::new(),
            parameter_attributes: super::FmiParameterAttributes::default(),
        })
    }

    /// Attach what each state derivative scalar reads, by solver Y slot of
    /// its state.
    #[must_use]
    pub fn with_derivative_reads(mut self, reads: Option<Vec<FmiDaeReads>>) -> Self {
        self.derivative_reads = reads;
        self
    }

    /// Attach the parameter-dependent attributes the lowering issued.
    #[must_use]
    pub fn with_parameter_attributes(mut self, attributes: super::FmiParameterAttributes) -> Self {
        self.parameter_attributes = attributes;
        self
    }

    /// The parameter-dependent attributes, resolved against the component.
    #[must_use]
    pub const fn parameter_attributes(&self) -> &super::FmiParameterAttributes {
        &self.parameter_attributes
    }

    /// Resolve the mode against the component it is attached to, and check
    /// that it is that component's: lowered for its storage layout, its
    /// algebraic variables distinct solver variables of the component that
    /// are no states, both systems square, and every output a function of
    /// the knowns.
    ///
    /// The systems are square when there are as many residual scalars as
    /// algebraic scalars, and as many initial residual scalars as initial
    /// algebraic scalars. An approx state counts with the scalars the
    /// initialization projects: FMI marks a whole array approx when it
    /// projects only some of its elements, and the others keep their start
    /// values.
    pub(super) fn resolve(mut self, host: &FmiDaeModeHost<'_>) -> Result<Self, FmiDaeModeError> {
        if self.layout != host.layout {
            return Err(FmiDaeModeError::new(format!(
                "the DAE mode was lowered for the storage layout {:?}, the component has {:?}",
                self.layout, host.layout
            )));
        }
        let variables = host.variables;
        let algebraic = self.algebraic(variables)?;
        let approx = variables
            .iter()
            .enumerate()
            .filter(|(_, variable)| {
                variable.role() == Some(Role::State)
                    && variable.initial() == Some(super::FmiInitial::Approx)
            })
            .map(|(index, _)| index)
            .collect::<Vec<_>>();
        let scalars = |indices: &[usize]| -> usize {
            indices
                .iter()
                .map(|&index| variables[index].scalar_count())
                .sum()
        };
        let projected_scalars = approx
            .iter()
            .filter_map(|&index| variables[index].storage())
            .map(|run| {
                (run.base()..run.base() + run.scalar_count())
                    .filter(|index| host.projected.contains(index))
                    .count()
            })
            .sum::<usize>();
        for (what, equations, unknowns) in [
            (
                "residual",
                self.residual_scalar_count(),
                scalars(&algebraic),
            ),
            (
                "initial residual",
                self.scalar_count(),
                projected_scalars + scalars(&algebraic),
            ),
        ] {
            if equations != unknowns {
                return Err(FmiDaeModeError::new(format!(
                    "{equations} {what} scalars for {unknowns} unknowns"
                )));
            }
        }
        let mut initial = approx;
        initial.extend(&algebraic);
        self.resolve_dependencies(variables, &algebraic)?;
        self.algebraic_variables = algebraic;
        self.initial_algebraic_variables = initial;
        self.parameter_attributes =
            std::mem::take(&mut self.parameter_attributes).resolve(variables);
        Ok(self)
    }

    /// The algebraic variables as indices of `variables`: each named once, a
    /// solver variable of the component and no state.
    fn algebraic(&self, variables: &[super::FmiVariable]) -> Result<Vec<usize>, FmiDaeModeError> {
        let mut algebraic = Vec::with_capacity(self.algebraic_names.len());
        for name in &self.algebraic_names {
            let refused =
                |why: &str| FmiDaeModeError::new(format!("algebraic variable {name} {why}"));
            let index = variables
                .iter()
                .position(|variable| variable.name() == name)
                .ok_or_else(|| refused("is not an FMI variable"))?;
            let variable = &variables[index];
            let solver = variable
                .storage()
                .is_some_and(|run| run.column() == super::FmiStorageColumn::Y);
            if !solver || variable.role() == Some(Role::State) {
                return Err(refused("is a state or no solver variable"));
            }
            if algebraic.contains(&index) {
                return Err(refused("is listed twice"));
            }
            algebraic.push(index);
        }
        Ok(algebraic)
    }

    /// Map what the outputs read to the knowns of the component.
    fn resolve_dependencies(
        &mut self,
        variables: &[super::FmiVariable],
        algebraic: &[usize],
    ) -> Result<(), FmiDaeModeError> {
        let knowns = Knowns::of(variables, algebraic);
        if let Some(reads) = &self.reads {
            for owner in &mut self.owners {
                let outputs = owner.first_output..owner.first_output + owner.scalar_count;
                let what = format!("the residual at {:?}", owner.span);
                owner.dependencies = Some(knowns.dependencies(&reads[outputs], &what)?);
            }
        }
        self.derivative_dependencies = variables
            .iter()
            .enumerate()
            .filter(|(_, variable)| variable.role() == Some(crate::SolveVariableStorageRole::State))
            .map(|(index, variable)| {
                let reads = self.derivative_reads.as_ref().zip(variable.storage());
                let dependencies = reads
                    .and_then(|(reads, run)| reads.get(run.base()..run.base() + run.scalar_count()))
                    .map(|reads| {
                        let what = format!("the derivative of {}", variable.name());
                        knowns.dependencies(reads, &what)
                    })
                    .transpose()?;
                Ok((index, dependencies))
            })
            .collect::<Result<_, FmiDaeModeError>>()?;
        Ok(())
    }

    /// Per state, as an index of the component's variables: the knowns its
    /// derivative depends on, where derivable.
    #[must_use]
    pub fn derivative_dependencies(&self) -> &[(usize, Option<FmiDaeDependencies>)] {
        &self.derivative_dependencies
    }

    /// The residuals `f_res` of Continuous-Time Mode.
    #[must_use]
    pub fn residuals(&self) -> &[FmiDaeResidual] {
        &self.owners[..self.residual_owners]
    }

    /// The initial equations; the initial residuals `f_ires` are these
    /// together with the residuals.
    #[must_use]
    pub fn initial_equations(&self) -> &[FmiDaeResidual] {
        &self.owners[self.residual_owners..]
    }

    /// The programs of all owners: residuals first, then initial equations.
    #[must_use]
    pub const fn programs(&self) -> &ScalarProgramBlock {
        &self.programs
    }

    #[must_use]
    pub fn residual_scalar_count(&self) -> usize {
        self.residuals()
            .iter()
            .map(|owner| owner.scalar_count)
            .sum()
    }

    #[must_use]
    pub fn scalar_count(&self) -> usize {
        self.owners.iter().map(|owner| owner.scalar_count).sum()
    }

    #[must_use]
    pub fn algebraic_variables(&self) -> &[usize] {
        &self.algebraic_variables
    }

    #[must_use]
    pub fn initial_algebraic_variables(&self) -> &[usize] {
        &self.initial_algebraic_variables
    }
}

/// The facts of the component a DAE mode is resolved against.
pub(super) struct FmiDaeModeHost<'a> {
    pub(super) variables: &'a [super::FmiVariable],
    /// The solver Y scalars the initialization projects.
    pub(super) projected: &'a std::collections::BTreeSet<usize>,
    /// The solver Y and parameter scalar counts of the component's storage.
    pub(super) layout: (usize, usize),
}

/// The DAE mode the lowering issued for a component, or why it has none.
pub type FmiDaeModeOutcome = Result<FmiDaeMode, FmiDaeModeError>;

/// Why a component has no DAE mode.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FmiDaeModeError {
    reason: Arc<str>,
}

impl FmiDaeModeError {
    pub fn new(reason: impl Into<String>) -> Self {
        Self {
            reason: Arc::from(reason.into()),
        }
    }

    #[must_use]
    pub fn reason(&self) -> &str {
        &self.reason
    }
}

impl fmt::Display for FmiDaeModeError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(formatter, "no fmi-ls-dae DAE mode: {}", self.reason)
    }
}

impl std::error::Error for FmiDaeModeError {}
