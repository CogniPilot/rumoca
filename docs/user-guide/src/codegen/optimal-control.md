# Optimal Control with CasADi (experimental)

This page computes an optimal swing-up for the cart-pole of
[CartPole: Learn Swing-Up and Balance](../simulation/cartpole.md) in your
browser. That page learns a feedback policy. Here an optimizer computes one
open-loop force trajectory from the hanging position to upright at rest. The
model file is the same.

The model measures the pole angle from upright in radians. The widget
sets `initialAngle` to π (hanging down) for this experiment. The default
horizon is 4 s. Force is limited to ±10 N and cart position to ±2 m at
the shooting nodes. These node constraints leave motion between nodes
unchecked.

Press **Solve swing-up** below. The first solve downloads
[casadi-wasm](https://www.npmjs.com/package/@casadi/casadi-wasm) (about 20 MB)
from unpkg.

<div><section id="casadi-ocp" aria-label="Cart-pole optimal control"></section></div>
<script type="module" src="../assets/optimal-control/widget.js"></script>

What happens when you press **Solve swing-up**:

1. **Rumoca** compiles the model and renders it with `casadi-js`, an
   experimental [custom target](./custom-targets.md) that lives next to this
   page (`assets/optimal-control/casadi-js/`). It is a JavaScript port of the
   built-in `casadi-ode` target, not a built-in target itself. The output is
   an ES module whose `build(ca)` returns a model object with a CasADi
   function `rhs(t, x, u, p)`, state names and parameter defaults. Open the panel below the
   plots to read it.
2. **CasADi** builds a direct multiple-shooting problem. The defaults use
   80 intervals of 0.05 s with 4 RK4 substeps each. The objective sums
   force squared times interval duration (N²·s). The
   problem fixes the start state, requires an upright final state at rest,
   and bounds the force and cart position. [fatrop](https://github.com/meco-group/fatrop)
   exploits the stage-wise structure of this problem; IPOPT solves the same
   problem for comparison.
3. **Rumoca** replays the optimal piecewise-constant force with its own
   simulator (`WasmSimulationSession`) and compares the states with the
   CasADi trajectory at every node. The status line reports the largest
   absolute difference across states and nodes. Check solver convergence
   first. Position, velocity, angle and angular velocity use different
   units, so inspect the individual plots before interpreting that number.

Edit the model to change the plant. For example, set a heavier `poleMass` and
solve again. The example needs states `x`, `v`, `theta` and `omega` and one
input. Because `casadi-js` follows `casadi-ode`, it accepts only explicit
ODEs without events.

To generate just the module outside the browser, run from the repository
root with `CartPole.mo` below replaced by
`examples/reinforcement_learning/cartpole/CartPole.mo`. Look for
`gen/CartPole_casadi.mjs`. This command does not run the optimizer.

```bash
rumoca compile CartPole.mo --model CartPole \
  --target docs/user-guide/src/assets/optimal-control/casadi-js --output gen/
```
