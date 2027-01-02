within Rumoca.Control;

// SPDX-License-Identifier: Apache-2.0

package Mpc "Online receding-horizon optimal control as a plain Modelica library"
  annotation(Documentation(info="<html>
<p>Start with
<a href=\"modelica://Rumoca.Control.Mpc.Test.DoubleIntegratorTrackingMpc\">DoubleIntegratorTrackingMpc</a>.
At each sample the controller predicts a sequence of states, compares them with the reference
and applies the first control in the sequence.
<a href=\"modelica://Rumoca.Control.Mpc.OcpSpec\">OcpSpec</a> sets the interval and horizon.
The default ten intervals of 0.05 s cover half a second.</p>
<p>The example uses
<a href=\"modelica://Rumoca.Control.Mpc.MultipleShooting\">MultipleShooting</a> with diagonal
weights on state errors, input effort and terminal error. Choose nonnegative weights on
<a href=\"modelica://Rumoca.Control.Mpc.PartialTranscription\">PartialTranscription</a>.
Negative entries are clamped to zero before taking square roots. This formulation imposes no
input or state bounds.</p>
<p>The block takes one step per sample and shifts the previous solution to start the next
solve. With N intervals and m inputs per interval, the default
<a href=\"modelica://Rumoca.Control.Mpc.gaussNewtonSqpStep\">gaussNewtonSqpStep</a> solves a
system of size N times m using <code>LinearAlgebra.SymmetricMatrix.solveMatrix</code>. The
symmetric matrix uses packed storage, but the solve is dense.</p>
<p>To adapt the example, supply the plant predictions and Jacobians at the published points.
The explicit ports avoid relying on function redeclaration for plant selection. Earlier
compiler limitations affected calls to redeclared functions and packages. Verify that a custom
<code>NlpSolver</code> actually runs on the intended backend before relying on it.</p>
<p>For sampled direct shooting,
<a href=\"modelica://Rumoca.Control.Mpc.selectCoordinateStep\">selectCoordinateStep</a>
compares scored controls and
<a href=\"modelica://Rumoca.Control.Mpc.pathIntegralUpdate\">pathIntegralUpdate</a> weights
Gaussian perturbations by rollout cost. The caller supplies dynamics, constraints and
costs.</p>
</html>"));
end Mpc;
