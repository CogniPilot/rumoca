//! The Solve IR wire schema version, and what each version changed.
//!
//! A serialized Solve model carries this number, and reading refuses any other.

/// 78 checks lazy quotient root/step activation and exact inactive private holds.
/// 79 to 88 carry this lineage's native-product Solve rows on top of that.
/// 89 carries checked producer partitions within one event-iteration declaration.
/// 90 carries source-checked direct Cartesian kinematic pairs.
/// 91 carries source-bound coupled mechanical mass/damping plans.
/// 93 carries `LinearOp::TensorIntegerPower`, the elementwise literal power,
/// which renumbers every later `LinearOp` variant.
/// 94 carries the accepted-step assertion refresh plan in the refresh owners.
/// 95 nests a phasor's component scalars, which an angle may be recorded
/// without.
/// 96 carries a declaration identity as a decimal string in JSON, and an
/// equation occurrence names its declaring class instead of a scope id.
/// 97 carries the assigned states a pure call hands over and receives, so a
/// record field is checked where it is read (#686).
/// 98 carries a guarded assignment's owning periodic clocks as a sorted set
/// (`clock_owners`), so a `when`/`elsewhen` over different sample clocks is
/// owned by each and issued in the clock-partition schedule.
/// 99 carries the arithmetic a problem's rows are evaluated in (`row_arithmetic`),
/// issued from the profile the compile request gives its pure calls.
/// 100 writes the given initial states and the Cartesian position/velocity
/// pairs as runs of consecutive indices, so a population's lists don't grow
/// the serialized model with its size.
/// 101 carries affine projection runs with checked row-to-target maps, runtime
/// tensor inputs and arguments on pure calls, and typed conditional guard,
/// rebind, and body regions. Replay checks those bindings and call interfaces.
/// 102 carries the forms a pure-call table derives its owners in; a primal
/// table derives no directional owners, and replay derives the forms it
/// records.
/// 103 carries, on each pure-call owner, the declared owner whose body it
/// is (`body_source`), so a replayed table shares an invocation's body as
/// its construction did; replay checks the source is earlier and identical.
/// 104 carries a tensor view axis whose start is a runtime Integer register
/// (`SolveTensorViewAxis::Window`); a window past either end faults.
/// 105 writes no body for an independent pure-call invocation: it names its
/// declared source (`body_source`), and replay issues it as a clone of that
/// owner, so the body and every fact derived from it are shared as in
/// construction. An owner that writes a body and names an earlier source, or
/// does neither, is refused.
/// 106 carries, on the event iteration schedule, the pass that follows an
/// advance of `pre` (`EventIterationSchedule::advanced_event_pass`), a
/// required field.
/// 107 carries the relation roots fixed for an event pass
/// (`SolveEventPartition::pass_fixed_relation_roots`), a required list that
/// validation derives again.
/// 108 carries a required binary scale on each periodic clock lattice.
/// 109 carries the interpolation quantity on each table read.
/// 110 carries the generated state sources of every executable chart.
/// 111 records the activation of each transaction target, including the
/// initial and terminal parameter lanes of a sampled algorithm.
/// 112 records a settled matrix output and its checked value program.
/// 113 binds ordered initialization matrix writes to their Boolean receivers.
/// 114 carries explicit timing operands on table lookup and event queries.
/// 115 requires canonical nonzero decimal FunctionConditionalOwnerId on JSON wire.
/// 116 derives matrix operand sparsity from the canonical node program; no pattern claim is serialized.
pub const SOLVE_SCHEMA_VERSION: u16 = 116;
