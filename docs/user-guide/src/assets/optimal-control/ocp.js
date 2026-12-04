// SPDX-License-Identifier: Apache-2.0
//
// Optimal control on a model rendered with the experimental casadi-js target.
//
// Direct multiple shooting: N intervals over [0, T], RK4 sub-steps of the
// generated rhs per interval, piecewise-constant inputs. Minimizes the integral
// of the squared inputs subject to the start state, final-state targets and
// simple bounds. The NLP is ordered stage by stage (X0, U0, X1, ...) and holds
// only gap-closing constraints x_{k+1} - F(x_k, u_k), the layout fatrop's
// structure detection expects; IPOPT solves the same NLP.

const given = v => v !== '' && v !== null && v !== undefined && Number.isFinite(Number(v));

export function solve(ca, model, problem) {
  const { T, N, substeps = 4, solver = 'fatrop' } = problem;
  const nx = model.N_Y, nu = model.N_U;
  const h = T / N / substeps;
  const p = ca.densify(model.init_params.call([ca.DM(problem.p)])[0]).nonzeros();
  const x0 = ca.densify(model.init_state.call([ca.DM(p)])[0]).nonzeros();

  // One shooting interval: RK4 sub-steps of the generated rhs.
  const xs = ca.SX.sym('x', nx), us = ca.SX.sym('u', nu), ts = ca.SX.sym('t');
  const f = (t, x) => model.rhs.call([t, x, us, ca.DM(p)])[0];
  let x = xs, t = ts;
  for (let j = 0; j < substeps; j++) {
    const k1 = f(t, x);
    const k2 = f(ca.plus(t, h / 2), ca.plus(x, ca.times(h / 2, k1)));
    const k3 = f(ca.plus(t, h / 2), ca.plus(x, ca.times(h / 2, k2)));
    const k4 = f(ca.plus(t, h), ca.plus(x, ca.times(h, k3)));
    x = ca.plus(x, ca.times(h / 6, ca.plus(ca.plus(k1, ca.times(2, k2)), ca.plus(ca.times(2, k3), k4))));
    t = ca.plus(t, h);
  }
  const step = ca.Function('step', [ts, xs, us], [x]);

  const X = [], U = [], w = [], lbw = [], ubw = [], w0 = [], g = [];
  const guess = (i, s) => (given(problem.xf[i]) ? (1 - s) * x0[i] + s * Number(problem.xf[i]) : x0[i]);
  for (let k = 0; k <= N; k++) {
    X.push(ca.SX.sym(`X${k}`, nx));
    w.push(X[k]);
    for (let i = 0; i < nx; i++) {
      let lo = given(problem.xmin[i]) ? Number(problem.xmin[i]) : -Infinity;
      let hi = given(problem.xmax[i]) ? Number(problem.xmax[i]) : Infinity;
      if (k === 0) lo = hi = x0[i];
      if (k === N && given(problem.xf[i])) lo = hi = Number(problem.xf[i]);
      lbw.push(lo); ubw.push(hi); w0.push(guess(i, k / N));
    }
    if (k === N) break;
    U.push(ca.SX.sym(`U${k}`, nu));
    w.push(U[k]);
    for (let i = 0; i < nu; i++) { lbw.push(problem.umin[i]); ubw.push(problem.umax[i]); w0.push(0); }
  }
  let J = ca.SX(0);
  for (let k = 0; k < N; k++) {
    g.push(ca.minus(X[k + 1], step.call([ca.DM(k * T / N), X[k], U[k]])[0]));
    J = ca.plus(J, ca.times(T / N, ca.sumsqr(U[k])));
  }
  const ng = N * nx;
  const options = solver === 'fatrop'
    ? { structure_detection: 'auto', equality: Array(ng).fill(true), print_time: false, 'fatrop.print_level': 0, 'fatrop.max_iter': 500 }
    : { print_time: false, 'ipopt.print_level': 0, 'ipopt.sb': 'yes', 'ipopt.max_iter': 500 };
  const nlpsol = ca.nlpsol('ocp', solver, { x: ca.vertcat(...w), f: J, g: ca.vertcat(...g) }, options);
  const started = performance.now();
  const sol = nlpsol.call({ x0: ca.DM(w0), lbx: ca.DM(lbw), ubx: ca.DM(ubw), lbg: ca.DM.zeros(ng), ubg: ca.DM.zeros(ng) });
  const elapsedMs = performance.now() - started;
  const stats = nlpsol.stats();

  const wopt = ca.densify(sol.x).nonzeros();
  const time = Array.from({ length: N + 1 }, (_, k) => k * T / N);
  const states = model.STATE_NAMES.map((_, i) => time.map((_, k) => wopt[k * (nx + nu) + i]));
  const inputs = model.INPUT_NAMES.map((_, i) => time.slice(0, N).map((_, k) => wopt[k * (nx + nu) + nx + i]));
  return {
    time, states, inputs, p, solver, elapsedMs,
    success: !!stats.success, iterations: stats.iter_count,
    // IPOPT reports a status string, fatrop a return code (0 = converged).
    status: typeof stats.return_status === 'string' ? stats.return_status
      : (stats.success ? 'converged' : `return code ${stats.return_status}`),
    objective: ca.densify(sol.f).nonzeros()[0],
    nVariables: wopt.length, nConstraints: ng,
  };
}

// Replay the optimal piecewise-constant input with Rumoca's own simulator and
// read the states at the shooting nodes.
export function replay(rumoca, source, modelName, model, result, parameters) {
  const session = rumoca.WasmSimulationSession.withInteractiveConfiguration(source, modelName, JSON.stringify({
    initial_inputs: model.INPUT_NAMES.map((name, i) => [name, result.inputs[i][0]]),
    parameters, atol: 1e-9, rtol: 1e-9,
  }));
  try {
    const states = model.STATE_NAMES.map(() => []);
    const read = () => session.read_values(JSON.stringify(model.STATE_NAMES)).forEach((v, i) => states[i].push(v));
    read();
    for (let k = 0; k + 1 < result.time.length; k++) {
      session.set_inputs(JSON.stringify(model.INPUT_NAMES.map((name, i) => [name, result.inputs[i][k]])));
      session.advance_to(result.time[k + 1]);
      read();
    }
    let maxDiff = 0;
    states.forEach((row, i) => row.forEach((v, k) => { maxDiff = Math.max(maxDiff, Math.abs(v - result.states[i][k])); }));
    return { states, maxDiff };
  } finally {
    session.free();
  }
}
