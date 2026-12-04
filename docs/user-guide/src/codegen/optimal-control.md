# Optimal Control with CasADi (experimental)

This page computes an optimal swing-up for the cart-pole of
[CartPole: Learn Swing-Up and Balance](../simulation/cartpole.md) in your
browser. That page learns a feedback policy. Here an optimizer computes one
open-loop force trajectory from the hanging position to upright at rest. The
model file is the same.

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
   an ES module whose `build(ca)` returns the CasADi function
   `rhs(t, x, u, p)`, as `casadi-ode` does in Python. Open the panel below the
   plots to read it.
2. **CasADi** builds a direct multiple-shooting problem: 80 intervals with
   4 RK4 sub-steps each, minimizing the integral of the squared force. The
   problem fixes the start state, requires an upright final state at rest,
   and bounds the force and cart position. [fatrop](https://github.com/meco-group/fatrop)
   exploits the stage-wise structure of this problem; IPOPT solves the same
   problem for comparison.
3. **Rumoca** replays the optimal piecewise-constant force with its own
   simulator (`WasmSimulationSession`) and compares the states with the
   CasADi trajectory at every node. The status line reports the largest
   difference between the two integrators.

Edit the model to change the plant. For example, set a heavier `poleMass` and
solve again. The example needs states `x`, `v`, `theta` and `omega` and one
input. Because `casadi-js` follows `casadi-ode`, it accepts only explicit
ODEs without events.

The target directory also works outside the browser:

```bash
rumoca compile CartPole.mo --model CartPole \
  --target docs/user-guide/src/assets/optimal-control/casadi-js --output gen/
```
