//! Dispatch checked operations over the row's one register file.
//! Only StoreOutput changes the expression selected by the caller.

mod products;
mod tensor_layout;
mod update;

use super::{
    SolveRowCConfig, SolveRowDialect, render_err, render_indexed_load_op, solve_reg,
    solve_reg_index, store_solve_reg,
};
use rumoca_ir_solve::{self as solve, LinearOp};

struct TypedRow<'a, 'r> {
    cfg: &'a SolveRowCConfig,
    dialect: SolveRowDialect<'r>,
    regs: &'a mut Vec<String>,
}

/// Typed twin of `render_solve_op_for`. The textual output must stay
/// byte-identical to the value-walk path (`{:?}` on f64 prints the same
/// shortest round-trip form serde_json uses; non-finite constants render
/// as the dialect infinity, matching serde_json's null for non-finite).
pub(super) fn render_solve_op_typed(
    op: &solve::LinearOp,
    cfg: &SolveRowCConfig,
    dialect: SolveRowDialect<'_>,
    regs: &mut Vec<String>,
    output: Option<String>,
) -> Result<Option<String>, minijinja::Error> {
    // Runtime-indexed parameter/seed loads are handled by a shared renderer.
    if render_indexed_load_op(op, cfg, dialect, regs)? {
        return Ok(output);
    }
    let mut row = TypedRow { cfg, dialect, regs };
    match op {
        LinearOp::Const { dst, value } => {
            let text = if value.is_finite() {
                format!("{value:?}")
            } else {
                dialect.infinity().to_string()
            };
            row.write(
                *dst,
                "const destination register",
                dialect.format_const(text),
            )?;
        }
        LinearOp::LoadTime { dst } => {
            row.write(*dst, "time destination register", cfg.time.clone())?;
        }
        LinearOp::LoadY { dst, index } => {
            row.write(*dst, "Y-load destination register", cfg.y_access(*index))?;
        }
        LinearOp::LoadP { dst, index } => {
            row.write(
                *dst,
                "parameter-load destination register",
                cfg.p_access(*index),
            )?;
        }
        LinearOp::LoadSeed { dst, index } => {
            let Some(seed) = cfg.seed_access(*index) else {
                return Err(render_err(
                    "LoadSeed requires a `seed` access pattern in solve-row C output",
                ));
            };
            row.write(*dst, "seed-load destination register", seed)?;
        }
        LinearOp::Move { dst, src } => {
            let value = row.read(*src, "move source register")?;
            row.write(*dst, "move destination register", value)?;
        }
        LinearOp::StoreOutput { src } => {
            return Ok(Some(row.read(*src, "store-output source register")?));
        }

        other => row.compute(other)?,
    }
    Ok(output)
}

impl TypedRow<'_, '_> {
    fn read(&self, reg: solve::Reg, context: &'static str) -> super::RenderResult {
        solve_reg(self.regs, solve_reg_index(reg, context)?)
    }

    fn write(
        &mut self,
        reg: solve::Reg,
        context: &'static str,
        value: String,
    ) -> Result<(), minijinja::Error> {
        store_solve_reg(self.regs, solve_reg_index(reg, context)?, value)
    }

    fn compute(&mut self, op: &LinearOp) -> Result<(), minijinja::Error> {
        let dialect = self.dialect;

        match op {
            LinearOp::LinearSolveComponent {
                dst,
                matrix_start,
                rhs_start,
                n,
                component,
            } => {
                let expr = dialect.render_linear_solve_component(
                    self.regs,
                    solve_reg_index(*matrix_start, "linear-solve matrix register")?,
                    solve_reg_index(*rhs_start, "linear-solve RHS register")?,
                    *n,
                    *component,
                )?;
                self.write(*dst, "linear-solve destination register", expr)?;
            }
            LinearOp::Unary { dst, op, arg } => {
                let arg = self.read(*arg, "unary argument register")?;
                self.write(
                    *dst,
                    "unary destination register",
                    dialect.render_unary(op.kind_name(), arg)?,
                )?;
            }
            LinearOp::Binary { dst, op, lhs, rhs } => {
                let lhs = self.read(*lhs, "binary lhs register")?;
                let rhs = self.read(*rhs, "binary rhs register")?;
                self.write(
                    *dst,
                    "binary destination register",
                    dialect.render_binary(op.kind_name(), lhs, rhs)?,
                )?;
            }
            LinearOp::Compare { dst, op, lhs, rhs } => {
                let lhs = self.read(*lhs, "compare lhs register")?;
                let rhs = self.read(*rhs, "compare rhs register")?;
                self.write(
                    *dst,
                    "compare destination register",
                    dialect.render_compare(op.kind_name(), lhs, rhs)?,
                )?;
            }
            LinearOp::Select {
                dst,
                cond,
                if_true,
                if_false,
            } => {
                let cond = self.read(*cond, "select condition register")?;
                let if_true = self.read(*if_true, "select true register")?;
                let if_false = self.read(*if_false, "select false register")?;
                self.write(
                    *dst,
                    "select destination register",
                    dialect.render_select(cond, if_true, if_false),
                )?;
            }

            other => return self.product(other),
        }
        Ok(())
    }
}
