within Rumoca.Control.Mpc;

// SPDX-License-Identifier: Apache-2.0

partial block PartialTranscription
  "Common replaceable interface for online receding-horizon transcriptions"
  parameter OcpSpec ocp = OcpSpec();
  parameter Real stateWeight[ocp.stateCount] = fill(1.0, ocp.stateCount)
    "Diagonal of the running state tracking weight Q";
  parameter Real inputWeight[ocp.inputCount] = fill(1.0, ocp.inputCount)
    "Diagonal of the running control effort weight R";
  parameter Real terminalWeight[ocp.stateCount] = fill(1.0, ocp.stateCount)
    "Diagonal of the terminal state tracking weight";
  replaceable function NlpSolver = Control.Mpc.gaussNewtonSqpStep
    constrainedby Control.Mpc.PartialNlpSolver
    "Per-iteration step solver for the transcribed problem";

  input Real currentState[ocp.stateCount] "Measured or estimated plant state";
  input Real reference[ocp.stateCount] "Tracking setpoint for the horizon";
  input Real stateJacobians[ocp.horizonLength * ocp.stateCount, ocp.stateCount]
    "Stacked A_k = df/dx of the prediction model at the query points";
  input Real inputJacobians[ocp.horizonLength * ocp.stateCount, ocp.inputCount]
    "Stacked B_k = df/du of the prediction model at the query points";
  input Real nominalNodes[ocp.horizonLength, ocp.stateCount]
    "f(x, u) of the prediction model at the query points";

  output Real linearizationStates[ocp.horizonLength, ocp.stateCount]
    "States at which the consumer must evaluate and linearize its model";
  output Real linearizationControls[ocp.horizonLength, ocp.inputCount]
    "Controls at which the consumer must evaluate and linearize its model";
  discrete output Real command[ocp.inputCount](each start=0.0)
    "First control of the optimized horizon, held between ticks";
  discrete output Boolean accepted(start=true)
    "The step solve of the last tick was accepted";
  discrete output Real predictedCost(start=0.0)
    "Half squared residual norm at the last linearization point";

  annotation(Documentation(info="<html>
<p>Supply the measured state and a reference with one entry per state. The first control in
the updated sequence becomes <code>command</code> and stays fixed until the next sample. Check
<code>accepted</code> at each tick.</p>
<p>For N intervals, n states and m inputs, evaluate the prediction model at the N rows of
<code>linearizationStates</code> and <code>linearizationControls</code>. Return one predicted
state per row of <code>nominalNodes</code>. Stack the n by n state Jacobians and n by m input
Jacobians vertically in interval order.</p>
<p>See
<a href=\"modelica://Rumoca.Control.Mpc.Test.doubleIntegratorLinearization\">doubleIntegratorLinearization</a>
for a finite-difference implementation. These ports keep the prediction model explicit even on
compilers that resolve a redeclared function to its default. The separate solver interface
defaults to
<a href=\"modelica://Rumoca.Control.Mpc.gaussNewtonSqpStep\">gaussNewtonSqpStep</a>.</p>
</html>"));
end PartialTranscription;
