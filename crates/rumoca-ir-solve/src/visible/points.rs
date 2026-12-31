use super::*;

impl VisibleProjection {
    fn member_start(&self, index: usize) -> usize {
        index.checked_sub(1).map_or(0, |i| self.member_ends[i])
    }

    fn member_at(&self, point: usize) -> Option<(&VisibleProjectionInput, usize)> {
        let index = self.member_ends.partition_point(|&end| end <= point);
        let member = self.members.get(index)?;
        Some((member, point - self.member_start(index)))
    }

    pub(super) fn index(&self, problem: &SolveProblem, name: &str) -> Option<usize> {
        for (index, member) in self.members.iter().enumerate() {
            let ordinal = match member {
                VisibleProjectionInput::Declaration(source) => {
                    let run = problem
                        .solve_layout
                        .variable_storage_runs
                        .get(source.declaration)?;
                    declaration_name_index(problem, source, run, name)
                }
                VisibleProjectionInput::Expression { names, .. } => {
                    names.iter().position(|candidate| candidate == name)
                }
            };
            if let Some(ordinal) = ordinal {
                return self.member_start(index).checked_add(ordinal);
            }
        }
        None
    }

    pub(super) fn name(&self, problem: &SolveProblem, point: usize) -> Option<String> {
        match self.member_at(point)? {
            (VisibleProjectionInput::Declaration(source), ordinal) => problem
                .layout
                .scalar_declaration_name(&source.binding, ordinal),
            (VisibleProjectionInput::Expression { names, .. }, ordinal) => {
                names.get(ordinal).cloned()
            }
        }
    }

    pub(super) fn slot(&self, problem: &SolveProblem, point: usize) -> Option<ScalarSlot> {
        let (VisibleProjectionInput::Declaration(source), ordinal) = self.member_at(point)? else {
            return None;
        };
        storage_point(
            problem
                .solve_layout
                .variable_storage_runs
                .get(source.declaration)?
                .base,
            ordinal,
        )
    }

    pub(super) fn metadata(
        &self,
        problem: &SolveProblem,
        point: usize,
    ) -> Option<SolveVariableMeta> {
        match self.member_at(point)? {
            (VisibleProjectionInput::Expression { metadata, .. }, ordinal) => {
                metadata.as_ref()?.get(ordinal).cloned()
            }
            (VisibleProjectionInput::Declaration(source), ordinal) => {
                let declaration = problem
                    .solve_layout
                    .variable_declarations
                    .get(source.declaration)?;
                let attrs = &source.attributes;
                Some(SolveVariableMeta {
                    name: problem
                        .layout
                        .scalar_declaration_name(&source.binding, ordinal)?,
                    source_span: attrs.source_span,
                    role: role_name(declaration.role()).into(),
                    is_state: declaration.role() == crate::SolveVariableStorageRole::State,
                    value_type: Some(format!("{:?}", declaration.value_kind())),
                    variability: attrs.variability.clone(),
                    time_domain: Some(declaration.time_domain().as_str().into()),
                    unit: attrs.unit.clone(),
                    start: attrs.start.clone(),
                    min: attrs.min.clone(),
                    max: attrs.max.clone(),
                    nominal: attrs.nominal.clone(),
                    fixed: attrs.fixed,
                    description: attrs.description.clone(),
                    state_coordinate: source
                        .state_coordinates
                        .binary_search_by_key(&ordinal, |fact| fact.0)
                        .ok()
                        .map(|index| source.state_coordinates[index].1.clone()),
                    phasor: source
                        .phasors
                        .binary_search_by_key(&ordinal, |fact| fact.0)
                        .ok()
                        .map(|index| source.phasors[index].1.clone()),
                })
            }
        }
    }
}

fn declaration_name_index(
    problem: &SolveProblem,
    source: &VisibleDeclarationInput,
    run: &crate::SolveVariableStorageRun,
    name: &str,
) -> Option<usize> {
    let slot = problem.layout.binding(name)?;
    let ordinal = match (run.base, slot) {
        (ScalarSlot::Y { index: base, .. }, ScalarSlot::Y { index, .. })
        | (ScalarSlot::P { index: base, .. }, ScalarSlot::P { index, .. }) => {
            index.checked_sub(base)?
        }
        _ => return None,
    };
    (ordinal < run.scalar_count
        && problem
            .layout
            .scalar_declaration_name(&source.binding, ordinal)
            .as_deref()
            == Some(name))
    .then_some(ordinal)
}
