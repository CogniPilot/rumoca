//! Exact source-issued helper bodies retain their own child-call namespace.

use super::*;

#[cfg(test)]
mod tests;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum BodyForm {
    Original,
    Directional,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(in crate::typed_program) struct BindingKey {
    lineage: usize,
    owner: SolvePureCallOwnerId,
    form: BodyForm,
}

#[derive(Clone, Copy, Debug)]
enum BoundBody<'source> {
    Original(&'source SolvePureCallOwner),
    Directional(&'source SolvePureCallDirectionalOwner),
}

/// Original interface position carried by an issued primal/tangent channel.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum SolveCallValueRole {
    Primal { original: usize },
    Tangent { original: usize },
}

fn roles(original: usize, tangent: bool) -> impl Iterator<Item = SolveCallValueRole> {
    std::iter::once(SolveCallValueRole::Primal { original })
        .chain(tangent.then_some(SolveCallValueRole::Tangent { original }))
}

/// One immutable helper body and its exact interface/source namespace.
///
/// This is a borrowed construction input, not a numerical graph or a target
/// call plan. Neither a raw body nor an interface-compatible table can be
/// substituted. Resolving a child retains the body's issued namespace.
#[derive(Clone, Copy, Debug)]
pub struct BoundSolvePureCallBody<'source> {
    table: &'source SolvePureCallTable,
    owner: &'source SolvePureCallOwner,
    body: BoundBody<'source>,
}

impl PartialEq for BoundSolvePureCallBody<'_> {
    fn eq(&self, other: &Self) -> bool {
        self.shares_binding(*other)
    }
}

impl Eq for BoundSolvePureCallBody<'_> {}

impl std::hash::Hash for BoundSolvePureCallBody<'_> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        std::hash::Hash::hash(&self.binding_key(), state);
    }
}

impl SolvePureCallTable {
    /// Bind the exact original body, preserving its raw value semantics.
    pub fn bind_original_body(
        &self,
        owner: SolvePureCallOwnerId,
        provenance: Span,
    ) -> Result<BoundSolvePureCallBody<'_>, SolveProgramConstructionError> {
        self.bind_body(owner, BodyForm::Original, provenance)
    }

    /// Bind the already-issued canonical directional body. Its auxiliary
    /// primal channel is not authority to replace the original body's values.
    pub fn bind_directional_body(
        &self,
        owner: SolvePureCallOwnerId,
        provenance: Span,
    ) -> Result<BoundSolvePureCallBody<'_>, SolveProgramConstructionError> {
        self.bind_body(owner, BodyForm::Directional, provenance)
    }

    fn bind_body(
        &self,
        owner: SolvePureCallOwnerId,
        form: BodyForm,
        provenance: Span,
    ) -> Result<BoundSolvePureCallBody<'_>, SolveProgramConstructionError> {
        let missing = || SolveProgramConstructionError::UnknownCallOwner { provenance };
        let owner = self.owner(owner).ok_or_else(missing)?;
        let body =
            match form {
                BodyForm::Original => BoundBody::Original(owner),
                BodyForm::Directional => BoundBody::Directional(owner.directional.as_ref().ok_or(
                    SolveProgramConstructionError::UnavailableDirectionalCall { provenance },
                )?),
            };
        Ok(BoundSolvePureCallBody {
            table: self,
            owner,
            body,
        })
    }
}

impl<'source> BoundSolvePureCallBody<'source> {
    /// The original source owner retained by this exact bound body.
    pub fn original_owner(self) -> &'source SolvePureCallOwner {
        self.owner
    }

    /// Issued body form; consumers do not select a derivative interpretation.
    pub fn is_directional(self) -> bool {
        self.form() == BodyForm::Directional
    }

    pub fn input_roles(self) -> impl Iterator<Item = SolveCallValueRole> + 'source {
        self.owner
            .inputs
            .iter()
            .enumerate()
            .flat_map(move |(index, ty)| {
                roles(
                    index,
                    self.form() == BodyForm::Directional
                        && matches!(ty.element_type(), SolveScalarType::Real { .. }),
                )
            })
    }

    pub fn output_roles(self) -> impl Iterator<Item = SolveCallValueRole> + 'source {
        self.owner
            .outputs
            .iter()
            .enumerate()
            .flat_map(move |(index, output)| {
                roles(
                    index,
                    self.form() == BodyForm::Directional && output.carries_tangent(),
                )
            })
    }

    /// Source recursion policy, retained independently of target placement.
    pub fn recursion_profile(self) -> SolveRecursionProfile {
        self.table.recursion
    }
    pub(in crate::typed_program) fn interface(
        self,
        id: SolvePureCallOwnerId,
    ) -> SolvePureCallInterface<'source> {
        match self.body {
            BoundBody::Original(owner) => SolvePureCallInterface {
                id,
                ..owner.interface()
            },
            BoundBody::Directional(owner) => owner.interface(id),
        }
    }

    pub fn body(self) -> &'source TypedProgram {
        match self.body {
            BoundBody::Original(owner) => &owner.body,
            BoundBody::Directional(owner) => &owner.body,
        }
    }

    pub fn inputs(self) -> &'source [SolveValueType] {
        match self.body {
            BoundBody::Original(owner) => &owner.inputs,
            BoundBody::Directional(owner) => &owner.inputs,
        }
    }

    pub fn outputs(self) -> &'source [SolvePureCallOutput] {
        match self.body {
            BoundBody::Original(owner) => &owner.outputs,
            BoundBody::Directional(owner) => &owner.outputs,
        }
    }

    /// Resolve a call selector in this body's own helper namespace. The
    /// consumer does not select a primal/directional mode for the child.
    /// This lookup alone does not prove a call occurs in the source body.
    pub fn resolve_child(
        self,
        owner: SolvePureCallOwnerId,
        provenance: Span,
    ) -> Result<Self, SolveProgramConstructionError> {
        self.table.bind_body(owner, self.form(), provenance)
    }

    /// Value-equal replay or a different body form has a different binding.
    pub fn shares_binding(self, other: Self) -> bool {
        self.binding_key() == other.binding_key()
    }

    /// The process-local lookup key. Bound bodies retain the lineage it names.
    pub(in crate::typed_program) fn binding_key(self) -> BindingKey {
        BindingKey {
            lineage: Arc::as_ptr(&self.table.immutable_lineage).addr(),
            owner: self.owner.id,
            form: self.form(),
        }
    }

    fn form(self) -> BodyForm {
        match self.body {
            BoundBody::Original(_) => BodyForm::Original,
            BoundBody::Directional(_) => BodyForm::Directional,
        }
    }
}
