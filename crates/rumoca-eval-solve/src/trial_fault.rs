//! The evaluation scope a value-form trial fault reaches the host through,
//! shared by every backend (the reference interpreter, Cranelift, wasm).
//!
//! A failed recording check (Solve IR's `SolvePureCallTable::trial_fault_code`)
//! writes its code into the invoking `NativeScratch`; when that invocation
//! returns, its owner forwards the code here. A host opens one scope around one
//! instance's trial-point evaluation, so a code belongs to exactly that
//! evaluation. A code forwarded with no scope open (a Jacobian evaluation, an
//! event or initialization refresh) is dropped: those points are not trial
//! states. Scopes nest and restore what they replace, as table faults do.
use rumoca_ir_solve::SolveTrialFaultCode;
use std::cell::Cell;

thread_local! {
    /// `None` outside a scope; inside, the scope's first code, or 0 for none.
    static SCOPE: Cell<Option<u64>> = const { Cell::new(None) };
}

struct ScopeGuard(Option<u64>);

impl Drop for ScopeGuard {
    fn drop(&mut self) {
        SCOPE.with(|scope| scope.set(self.0));
    }
}

/// Run `evaluate` in a fresh trial-fault scope and return the first code a
/// value-form check recorded during it, if any.
pub fn with_trial_fault_scope<R>(evaluate: impl FnOnce() -> R) -> (R, Option<SolveTrialFaultCode>) {
    let guard = ScopeGuard(SCOPE.with(|scope| scope.replace(Some(0))));
    let result = evaluate();
    let code = SCOPE
        .with(Cell::get)
        .and_then(SolveTrialFaultCode::from_bits);
    drop(guard);
    (result, code)
}

/// Keep `code` (a nonzero cell value) as the open scope's fault unless it has
/// one already; with no scope open it is dropped.
pub fn forward_trial_fault(code: u64) {
    SCOPE.with(|scope| {
        if scope.get() == Some(0) {
            scope.set(Some(code));
        }
    });
}
