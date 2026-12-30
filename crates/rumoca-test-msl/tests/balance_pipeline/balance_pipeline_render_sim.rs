use super::*;
use std::collections::HashSet;

pub(super) fn simulation_solver_override() -> Option<String> {
    // No solver override; use the model's experiment annotation (else auto).
    None
}

pub(super) fn simulation_stop_time_override() -> Option<f64> {
    // No stop-time override; use the model's experiment annotation.
    None
}

pub(super) struct RenderSimSetup {
    sim_attempted: AtomicUsize,
    sim_completed: AtomicUsize,
    sim_ok_live: AtomicUsize,
    sim_nan_live: AtomicUsize,
    sim_timeout_live: AtomicUsize,
    sim_solver_fail_live: AtomicUsize,
    sim_balance_fail_live: AtomicUsize,
    sim_target_names: Option<HashSet<String>>,
    sim_target_models: Vec<String>,
    total_sim_targets: usize,
}

impl RenderSimSetup {
    fn new(sim_target_models: Vec<String>, run_simulation: bool) -> Self {
        let total_sim_targets = sim_target_models.len();
        let sim_target_names = run_simulation.then(|| sim_target_models.iter().cloned().collect());
        if run_simulation {
            println!("Selected standalone simulation targets: {total_sim_targets}");
        }

        Self {
            sim_attempted: AtomicUsize::new(0),
            sim_completed: AtomicUsize::new(0),
            sim_ok_live: AtomicUsize::new(0),
            sim_nan_live: AtomicUsize::new(0),
            sim_timeout_live: AtomicUsize::new(0),
            sim_solver_fail_live: AtomicUsize::new(0),
            sim_balance_fail_live: AtomicUsize::new(0),
            sim_target_names,
            sim_target_models,
            total_sim_targets,
        }
    }

    pub(super) fn context(&self, run_simulation: bool) -> RenderSimContext<'_> {
        RenderSimContext {
            run_simulation,
            sim_target_names: self.sim_target_names.as_ref(),
            total_sim_targets: self.total_sim_targets,
            sim_attempted: &self.sim_attempted,
            sim_completed: &self.sim_completed,
            sim_ok_live: &self.sim_ok_live,
            sim_nan_live: &self.sim_nan_live,
            sim_timeout_live: &self.sim_timeout_live,
            sim_solver_fail_live: &self.sim_solver_fail_live,
            sim_balance_fail_live: &self.sim_balance_fail_live,
        }
    }

    pub(super) fn print_summary(&self, run_simulation: bool) {
        if run_simulation {
            println!(
                "Attempted {} simulations across {} parity targets",
                self.sim_attempted.load(Ordering::Relaxed),
                self.total_sim_targets,
            );
        } else {
            println!("Simulation skipped (compile+balance mode).");
        }
    }

    pub(super) fn sim_target_models(&self) -> Vec<String> {
        self.sim_target_models.clone()
    }
}

fn apply_default_sim_set_mode_selection(names: &mut Vec<String>) {
    let mode = sim_set_mode();
    if mode == SimSetMode::Full {
        println!(
            "Simulation set mode ({mode}): keeping all {} standalone examples",
            names.len()
        );
        return;
    }

    let limit = sim_set_limit();
    if limit >= names.len() {
        println!(
            "Simulation set mode ({mode}) selected {}/{} standalone examples (sim_set_limit={})",
            names.len(),
            names.len(),
            limit
        );
        return;
    }

    eprintln!(
        "WARNING: simulation set mode ({mode}) is using compile-scope order fallback for streaming compile (full live state-count ranking still requires retaining all compile results)"
    );
    apply_lexical_mode_limit(names, mode, limit);
}

fn apply_lexical_mode_limit(names: &mut Vec<String>, mode: SimSetMode, limit: usize) {
    match mode {
        SimSetMode::Short => names.truncate(limit),
        SimSetMode::Long => {
            let keep_from = names.len().saturating_sub(limit);
            *names = names.split_off(keep_from);
        }
        SimSetMode::Full => {}
    }
}

pub(super) fn begin_chunked_render_sim_setup(
    mut names: Vec<String>,
    focused: bool,
    run_simulation: bool,
) -> RenderSimSetup {
    if run_simulation && !focused {
        apply_default_sim_set_mode_selection(&mut names);
    }
    RenderSimSetup::new(names, run_simulation)
}
