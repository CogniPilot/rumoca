// SPDX-License-Identifier: Apache-2.0
within Rumoca.RigidBody.Ground;
function estimateTireSlip "Infer tire slip in the rising region of a combined-slip brush curve"
  input Real force[2](each unit="N") "Demanded force in the wheel frame, forward then right";
  input Real grip(unit="N",min=0) "Friction coefficient times normal load";
  input Real peakSlip[2] "Longitudinal slip ratio and tangent of slip angle at peak force";
  output Real slip[2] "Slip ratio and tangent of slip angle, with lateral slip opposing lateral force";
protected
  Real demand(unit="N");
  Real utilization;
  Real root;
algorithm
  demand := sqrt(force*force);
  utilization := min(1,demand/max(1,grip));
  // Invert force = 1 - (1 - slip)^3. Rationalizing the numerator
  // keeps the estimate proportional to force even near zero.
  root := (1-utilization)^(1/3);
  slip := if grip>1 then
    {force[1]*peakSlip[1],-force[2]*peakSlip[2]}/
      (max(grip,demand)*(1+root+root^2)) else zeros(2);
end estimateTireSlip;
