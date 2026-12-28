// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 The NablaPO Authors
// Copyright 2026 CogniPilot Foundation.
// Adapted to Modelica from sailab-ai/NablaPO 7519cca, tasks/hoi/{env,geometry}.py.
// The input frames use the native world coordinates of the reference clip.
model BoxCarry "Rates of the eleven G1 lift and carry returns and two object errors"
  constant Integer anchor=8 "Torso in the 14 tracked links";
  constant Real dt=0.02;
  input Real position[14,3], referencePosition[14,3];
  input Real attitude[14,3,3], referenceAttitude[14,3,3];
  input Real linear[14,3], referenceLinear[14,3];
  input Real angular[14,3], referenceAngular[14,3];
  input Real joint[29], lower[29], upper[29], previous[29], applied[29];
  input Real contact[11], label[11], weight[11];
  input Real box[3], referenceBox[3], boxR[3,3], referenceBoxR[3,3];
  Real score[13](each start=0,each fixed=true);
protected
  Real yaw, c, s, rot[3,3], center[3], relativePosition[14,3], relativeRotation[14,3,3];
  Real attitudeError[3,3], sine[3], angle;
equation
  yaw = atan2(sum(attitude[anchor,2,:].*referenceAttitude[anchor,1,:]),
              sum(attitude[anchor,1,:].*referenceAttitude[anchor,1,:]));
  c = cos(yaw);
  s = sin(yaw);
  rot = [c,-s,0; s,c,0; 0,0,1];
  center = {position[anchor,1],position[anchor,2],referencePosition[anchor,3]};
  for i in 1:14 loop
    relativePosition[i,:] = center + rot*(referencePosition[i,:]-referencePosition[anchor,:]);
    relativeRotation[i,:,:] = rot*referenceAttitude[i,:,:];
  end for;
  attitudeError = transpose(referenceBoxR)*boxR;
  sine = 0.5*{attitudeError[3,2]-attitudeError[2,3], attitudeError[1,3]-attitudeError[3,1],
              attitudeError[2,1]-attitudeError[1,2]};
  angle = atan2(sqrt(sum(sine.^2)+1e-8),
                0.5*(attitudeError[1,1]+attitudeError[2,2]+attitudeError[3,3]-1));
  der(score[1]) = dt*0.5*exp(-sum((position[anchor,:]-referencePosition[anchor,:]).^2)/0.09);
  der(score[2]) = dt*0.5*exp(-0.5*sum((attitude[anchor,:,:]-referenceAttitude[anchor,:,:]).^2)/0.16);
  der(score[3]) = dt*exp(-sum((relativePosition-position).^2)/14/0.09);
  der(score[4]) = dt*exp(-0.5*sum((relativeRotation-attitude).^2)/14/0.16);
  der(score[5]) = dt*exp(-sum((linear-referenceLinear).^2)/14);
  der(score[6]) = dt*exp(-sum((angular-referenceAngular).^2)/14/3.14^2);
  der(score[7]) = -dt*0.1*sum((applied-previous).^2);
  der(score[8]) = -dt*2*sum(max(joint[j]-upper[j],0.0)+max(lower[j]-joint[j],0.0) for j in 1:29);
  der(score[9]) = dt*0.5*sum(weight[j]*(1-(contact[j]-label[j])^2) for j in 1:11)/max(sum(weight),1.0);
  der(score[10]) = dt*exp(-sum((box-referenceBox).^2)/0.15^2);
  der(score[11]) = dt*0.5*(0.5*exp(-0.5*sum((boxR-referenceBoxR).^2)/0.16)
                     +0.5*(1-angle/3.141592653589793));
  der(score[12]) = sqrt(sum((box-referenceBox .+ 1e-12).^2));
  der(score[13]) = angle;
end BoxCarry;
