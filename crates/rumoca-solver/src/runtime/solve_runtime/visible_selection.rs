//! Selected visible values: the full read restricted to the outputs a caller
//! names, so a few names cost a few rows.

use super::*;

#[derive(Clone, Default)]
pub(super) struct Selection {
    entries: Vec<Option<VisibleValuePlanEntry>>,
    rows: Vec<usize>,
}

impl Selection {
    fn build<N: AsRef<str>>(
        names: &[N],
        index: &FxHashMap<String, usize>,
        plan: &VisibleValuePlan,
    ) -> Result<Self, RuntimeSolveError> {
        let mut next = Self::default();
        reserve_runtime_vec_capacity(&mut next.entries, names.len(), "selected entries")?;
        for name in names {
            let name = name.as_ref();
            let Some(&output) = index.get(name) else {
                next.entries.push(None);
                continue;
            };
            let entry = plan.entries.get(output).copied().ok_or_else(|| {
                visible_value_index_error(name, output, plan.entries.len(), "visible value plan")
            })?;
            if let VisibleValuePlanEntry::Expression { source_row } = entry {
                next.rows.push(source_row);
            }
            next.entries.push(Some(entry));
        }
        next.rows.sort_unstable();
        next.rows.dedup();
        Ok(next)
    }
}

impl ScalarExecutionView<'_> {
    /// The visible values `names` select into `selected`, in request order
    /// with repeats; `None` for a name that is no visible output. Returns how
    /// many values the full read holds at the same point.
    ///
    /// Each value is the one [`Self::visible_values`] holds for that output. A
    /// direct source is read alone; an expression output takes the value of
    /// its group's source row, evaluated by the evaluator the full read runs
    /// over every source row. Without a plan the full read is the only
    /// evaluator, so it runs whole into the reused scratch.
    pub fn visible_values_selected<N: AsRef<str>>(
        &self,
        y: &[f64],
        params: &[f64],
        t: f64,
        names: &[N],
        selected: &mut Vec<Option<f64>>,
    ) -> Result<usize, RuntimeSolveError> {
        selected.clear();
        reserve_runtime_vec_capacity(selected, names.len(), "selected visible values")?;
        let index = &self.scalar.visible_name_index;
        let mut values = self.scalar.visible_scratch.borrow_mut();
        let Some(plan) = &self.scalar.visible_value_plan else {
            self.visible_values_into(y, params, t, &mut values)?;
            selected.extend(names.iter().map(|name| {
                let output = *index.get(name.as_ref())?;
                values.get(output).copied()
            }));
            return Ok(values.len());
        };
        let mut cache = self.scalar.visible_selection.borrow_mut();
        let selection = cache.resolve(names, || Selection::build(names, index, plan))?;
        for entry in &selection.entries {
            selected.push(match entry {
                Some(VisibleValuePlanEntry::Direct(source)) => {
                    Some(direct_visible_value(*source, y, params, t)?)
                }
                _ => None,
            });
        }
        if selection.rows.is_empty() {
            return Ok(plan.entries.len());
        }
        resize_runtime_values(&mut values, plan.entries.len(), 0.0, "visible values")?;
        self.eval_visible_expression_rows(
            &selection.rows,
            RowEvalPoint { y, p: params, t },
            &mut values,
        )?;
        for (target, entry) in selected.iter_mut().zip(&selection.entries) {
            let Some(VisibleValuePlanEntry::Expression { source_row }) = *entry else {
                continue;
            };
            *target =
                Some(*values.get(source_row).ok_or_else(|| {
                    plans::visible_plan_output_index_error(source_row, values.len())
                })?);
        }
        Ok(plan.entries.len())
    }
}
