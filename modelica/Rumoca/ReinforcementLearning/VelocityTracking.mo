// SPDX-License-Identifier: Apache-2.0
within Rumoca.ReinforcementLearning;
package VelocityTracking "Common command convention for walking tasks"
  function error "Measured forward speed, left speed and yaw rate minus their commands"
    input Real bodyVelocity[3](each unit="m/s") "Body-frame linear velocity";
    input Real bodyAngularVelocity[3](each unit="rad/s") "Body-frame angular velocity";
    input Real command[3] "Forward and left speed in m/s, then yaw rate in rad/s";
    output Real trackingError[3] "Linear errors in m/s, yaw-rate error in rad/s";
  algorithm
    trackingError := {bodyVelocity[1],bodyVelocity[2],bodyAngularVelocity[3]} - command;
  end error;

  function flatScore "Gaussian walk command and balance rewards over a control interval"
    input Real speedErrorSquared, yawError;
    input Real uprightness;
    input Real angularSpeedSquared;
    input Real actionChangeSquared;
    input Real controlStep(unit="s");
    input Boolean fallen;
    output Real score;
  protected
    Real speedScore, yawScore, uprightScore, angularMotionPenalty, actionChangePenalty;
  algorithm
    speedScore := 2*exp(-speedErrorSquared/0.1);
    yawScore := 2*exp(-yawError^2/0.5);
    uprightScore := 2*exp(-(1-uprightness)^2/0.05);
    angularMotionPenalty := 0.05*angularSpeedSquared;
    actionChangePenalty := 0.1*actionChangeSquared;
    score := controlStep*(speedScore+yawScore+uprightScore-angularMotionPenalty-actionChangePenalty)
      - (if fallen then 1 else 0);
  end flatScore;

  function broadTracking "Bounded velocity guidance with a slowly decaying gradient"
    input Real normalizedError[:] "Velocity residual divided by the error at half maximum";
    output Real score(min=0,max=1);
  algorithm
    score := 1 / (1 + normalizedError * normalizedError);
  end broadTracking;

  annotation(Documentation(info="<html><p>Walking tasks share the command order:
forward speed, left speed and yaw rate. Express both measured velocity vectors
in the robot's body frame before evaluating the error. Each task chooses how
to scale and reward those three errors.</p><p>For first-order training, broadTracking supplies a Cauchy score. Its slope decays algebraically at large errors. Weight this term separately when testing alternative training gradients.</p></html>"));
end VelocityTracking;
