within Rumoca.Control.Mpc;

// SPDX-License-Identifier: Apache-2.0

record OcpSpec "Fixed-horizon quadratic tracking optimal control problem"
  Integer stateCount(min=1) = 2 "Plant state dimension nx";
  Integer inputCount(min=1) = 1 "Control input dimension nu";
  Integer horizonLength(min=1) = 10 "Number of shooting intervals N";
  Real samplePeriod(unit="s", min=1.0e-9) = 0.05
    "Control tick and shooting-interval length";
  Real regularization(min=0.0) = 1.0e-9
    "Diagonal damping the step solver may add to its normal matrix";
  annotation(Documentation(info="<html>
<p>Set the dimensions of one state and control, the number of intervals and the sample period
in seconds. Multiplying <code>horizonLength</code> by <code>samplePeriod</code> gives the
prediction duration. The default diagonal damping of 1e-9 acts on the step solve.</p>
<p>The weight vectors live on
<a href=\"modelica://Rumoca.Control.Mpc.PartialTranscription\">PartialTranscription</a> to
avoid sizing record fields from sibling fields. Supply one running and one terminal weight per
state, and one effort weight per input.</p>
</html>"));
end OcpSpec;
