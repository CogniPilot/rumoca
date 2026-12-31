//! The values a run records at each output sample: the planned visible rows
//! evaluated at one solver point, by name or as the whole visible set.

use super::*;

impl ScalarExecutionView<'_> {
    pub fn record_visible_sample(
        &self,
        data: &mut [Vec<f64>],
        solver_y: &[f64],
        params: &[f64],
        t: f64,
    ) -> Result<(), RuntimeSolveError> {
        let mut values = self.scalar.visible_scratch.borrow_mut();
        self.visible_values_into(solver_y, params, t, &mut values)?;
        push_visible_values(data, &values)
    }

    pub fn visible_values(
        &self,
        y: &[f64],
        params: &[f64],
        t: f64,
    ) -> Result<Vec<f64>, RuntimeSolveError> {
        let mut values = Vec::new();
        self.visible_values_into(y, params, t, &mut values)?;
        Ok(values)
    }

    /// The caller keeps its last complete row on failure. After a successful
    /// read it lends the previous row's storage to the next evaluation.
    pub(crate) fn replace_visible_values(
        &self,
        y: &[f64],
        params: &[f64],
        t: f64,
        values: &mut Vec<f64>,
    ) -> Result<(), RuntimeSolveError> {
        let mut next = self.scalar.visible_scratch.borrow_mut();
        self.visible_values_into(y, params, t, &mut next)?;
        std::mem::swap(values, &mut *next);
        Ok(())
    }

    pub(super) fn visible_values_into(
        &self,
        y: &[f64],
        params: &[f64],
        t: f64,
        values: &mut Vec<f64>,
    ) -> Result<(), RuntimeSolveError> {
        if let Some(plan) = &self.scalar.visible_value_plan {
            resize_runtime_values(values, plan.entries.len(), 0.0, "visible values")?;
            self.write_planned_visible_values(plan, y, params, t, values)?;
            return Ok(());
        }
        if self.scalar.visible_value_rows.len() == self.model.visible_projection.scalar_count() {
            resize_runtime_values(
                values,
                self.scalar.visible_value_rows.len(),
                0.0,
                "visible values",
            )?;
            self.eval_lifecycle_block(
                &self.scalar.visible_value_rows,
                RowEvalPoint { y, p: params, t },
                values,
            )?;
            return Ok(());
        }
        if self.scalar.lifecycle().is_some() {
            return Err(RuntimeSolveError::solve_ir(
                "prepared visible output extent differs from its source",
            ));
        }
        let computed =
            visible_values_with_context(&self.model, y, params, t, self.row_eval_context())?;
        copy_runtime_values_into(values, &computed, "visible values")
    }

    pub(super) fn write_planned_visible_values(
        &self,
        plan: &VisibleValuePlan,
        y: &[f64],
        params: &[f64],
        t: f64,
        values: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        let point = RowEvalPoint { y, p: params, t };
        plan.write_direct_values(point, values)?;
        if !plan.expression_rows.is_empty() {
            self.eval_visible_expression_rows(&plan.expression_rows, point, values)?;
            copy_grouped_expression_values(plan, values)?;
        }
        Ok(())
    }

    /// Evaluate the visible expression rows `rows`, each into its own slot of
    /// `values`: the one evaluator of a planned read, full or selected.
    pub(super) fn eval_visible_expression_rows(
        &self,
        rows: &[usize],
        point: RowEvalPoint<'_>,
        values: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        self.eval_single_output_rows_with_native(
            SpecializedRows {
                block: &self.scalar.visible_value_rows,
                cache: &self.scalar.compiled_visible_rows,
                failed: &self.scalar.failed_visible_rows,
            },
            rows,
            point,
            values,
        )
    }

    pub fn visible_values_for_names(
        &self,
        y: &[f64],
        params: &[f64],
        t: f64,
        names: &[String],
    ) -> Result<IndexMap<String, f64>, RuntimeSolveError> {
        if self.scalar.visible_value_rows.len() == self.model.visible_projection.scalar_count() {
            return self.visible_values_for_names_from_rows(y, params, t, names);
        }
        let all_values = self.visible_values(y, params, t)?;
        let mut values = IndexMap::new();
        reserve_runtime_index_map_capacity(&mut values, names.len(), "visible name values")?;
        for name in names {
            let Some(idx) = self.scalar.visible_name_index.get(name).copied() else {
                continue;
            };
            let value = all_values.get(idx).copied().ok_or_else(|| {
                visible_value_index_error(name, idx, all_values.len(), "visible values")
            })?;
            values.insert(name.clone(), value);
        }
        Ok(values)
    }

    pub(super) fn visible_values_for_names_from_rows(
        &self,
        y: &[f64],
        params: &[f64],
        t: f64,
        names: &[String],
    ) -> Result<IndexMap<String, f64>, RuntimeSolveError> {
        let mut values = IndexMap::new();
        reserve_runtime_index_map_capacity(&mut values, names.len(), "visible row name values")?;
        for name in names {
            if let Some(value) = self.visible_value_from_row(name, y, params, t)? {
                values.insert(name.clone(), value);
            }
        }
        Ok(values)
    }

    pub(super) fn visible_value_from_row(
        &self,
        name: &str,
        y: &[f64],
        params: &[f64],
        t: f64,
    ) -> Result<Option<f64>, RuntimeSolveError> {
        let Some(idx) = self.scalar.visible_name_index.get(name).copied() else {
            return Ok(None);
        };
        if idx >= self.scalar.visible_value_rows.len() {
            return Err(visible_value_index_error(
                name,
                idx,
                self.scalar.visible_value_rows.len(),
                "visible value rows",
            ));
        }
        let value = if self.scalar.lifecycle().is_some() {
            self.eval_lifecycle_row(
                &self.scalar.visible_value_rows,
                idx,
                RowEvalPoint { y, p: params, t },
            )?
        } else {
            self.scalar.visible_value_rows.eval_row_with_context(
                idx,
                y,
                params,
                t,
                self.row_eval_context(),
            )?
        };
        Ok(Some(value))
    }
}
