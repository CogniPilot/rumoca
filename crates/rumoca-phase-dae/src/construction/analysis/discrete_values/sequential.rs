//! Reaching reads for an unclocked section whose only joins are ordinary
//! Boolean expressions. Entry values come from `pre` (MLS §11.1.2).

use super::super::model_algorithms::uses_sequential_values;
use super::*;
use rumoca_core::Statement;

type Reads = HashSet<DiscreteTargetKey>;
type Definitions = HashMap<InstanceId, Reads>;

/// Each read sees the expressions reaching that assignment. Keep dependencies
/// from earlier actions because each branch still has its own guard and operands.
pub(super) fn resolve(
    flat: &flat::Model,
    roles: &HashMap<VarName, PlannedRole>,
    statements: &[Statement],
    targets: &mut [SourceTarget],
) {
    let mut values = targets
        .iter()
        .map(|target| (target.key(flat).instance(), Reads::new()))
        .collect();
    let section = Section {
        flat,
        roles,
        targets,
    };
    if section
        .sequence(statements, &Reads::new(), &mut values)
        .is_none()
    {
        return;
    }
    for target in targets {
        target.dependencies = values
            .remove(&target.key(flat).instance())
            .expect("one value per section target");
    }
}

struct Section<'a> {
    flat: &'a flat::Model,
    roles: &'a HashMap<VarName, PlannedRole>,
    targets: &'a [SourceTarget],
}

impl Section<'_> {
    /// A history operator or call can observe a current coordinate outside
    /// the assignment environment. Keep the original ordering in that case.
    fn extend(&self, reads: &mut Reads, operand: &Expression, values: &Definitions) -> Option<()> {
        for read in current_discrete_dependencies(self.flat, operand, self.roles) {
            let Some(definition) = values.get(&read.instance()) else {
                reads.insert(read);
                continue;
            };
            if !uses_sequential_values(self.flat, operand) {
                return None;
            }
            reads.extend(definition.iter().cloned());
        }
        Some(())
    }

    fn inputs<'expr>(
        &self,
        controls: &Reads,
        values: &Definitions,
        operands: impl IntoIterator<Item = &'expr Expression>,
    ) -> Option<Reads> {
        let mut reads = controls.clone();
        for operand in operands {
            self.extend(&mut reads, operand, values)?;
        }
        Some(reads)
    }

    fn sequence(
        &self,
        statements: &[Statement],
        controls: &Reads,
        values: &mut Definitions,
    ) -> Option<()> {
        for statement in statements {
            match statement {
                Statement::Assignment { .. } | Statement::FunctionCall { .. } => {
                    self.assign(statement, controls, values)?;
                }
                Statement::If {
                    cond_blocks,
                    else_block,
                    ..
                } => {
                    self.conditional(cond_blocks, else_block.as_deref(), controls, values)?;
                }
                Statement::For {
                    indices, equations, ..
                } => {
                    // The event tensor plan checks that iterations are independent.
                    let guarded =
                        self.inputs(controls, values, indices.iter().map(|i| &i.range))?;
                    self.sequence(equations, &guarded, values)?;
                }
                Statement::Assert { .. } => {}
                _ => return None,
            }
        }
        Some(())
    }

    fn assign(
        &self,
        statement: &Statement,
        controls: &Reads,
        values: &mut Definitions,
    ) -> Option<()> {
        let statements = std::slice::from_ref(statement);
        let reads = self.inputs(
            controls,
            values,
            function_shapes::statement_expression_roots(statements),
        )?;
        let mut writes = HashSet::new();
        collect_algorithm_writes(statements, &mut writes);
        for target in self.targets {
            if writes
                .iter()
                .any(|name| source_target_contains(name, &target.name))
            {
                values
                    .get_mut(&target.key(self.flat).instance())?
                    .extend(reads.iter().cloned());
            }
        }
        Some(())
    }

    fn conditional(
        &self,
        blocks: &[rumoca_core::StatementBlock],
        fallback: Option<&[Statement]>,
        controls: &Reads,
        values: &mut Definitions,
    ) -> Option<()> {
        let entry = values.clone();
        let mut guarded = controls.clone();
        let branches = blocks
            .iter()
            .map(|block| (Some(&block.cond), block.stmts.as_slice()))
            .chain(fallback.map(|statements| (None, statements)));
        for (condition, statements) in branches {
            if let Some(condition) = condition {
                self.extend(&mut guarded, condition, &entry)?;
            }
            let mut branch = entry.clone();
            self.sequence(statements, &guarded, &mut branch)?;
            for (target, reads) in branch {
                values.get_mut(&target)?.extend(reads);
            }
        }
        Some(())
    }
}
