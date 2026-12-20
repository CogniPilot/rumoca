// SPDX-License-Identifier: Apache-2.0
package FloatingAdjointBench "Compare two pullbacks of the same generated floating position update"
  import Quat = Rumoca.LieGroups.SO3.Quat;
  import Sensitivity = Rumoca.MultiBodyLie.FloatingStepSensitivity;

  function ambientPullBack "Differentiate the normalized quaternion update in storage coordinates"
    input Real q[4];
    input Real angularVelocity[3];
    input Real seed[6];
    input Real step;
    output Real adjoint[12];
  protected
    Real increment[4];
    Real raw[4];
    Real next[4];
    Real world[3];
    Real normalizedAdjoint[4];
    Real rawAdjoint[4];
    Real initialAdjoint[4];
    Real exponentialAdjoint[4];
  algorithm
    increment := Quat.exp_map(step*angularVelocity);
    raw := Quat.product(q,increment);
    next := Quat.normalize(raw);
    world := Quat.rotate(next,seed[1:3]);
    normalizedAdjoint := 2*Quat.product(next,cat(1,{0.0},seed[4:6]));
    rawAdjoint := (normalizedAdjoint-next*(next*normalizedAdjoint))/sqrt(raw*raw);
    initialAdjoint := Quat.product(Quat.inverse(q),Quat.product(rawAdjoint,Quat.inverse(increment)));
    exponentialAdjoint := Quat.product(Quat.inverse(increment),Quat.product(Quat.inverse(q),rawAdjoint));
    adjoint := cat(1,Quat.rotate(Quat.inverse(q),world),0.5*initialAdjoint[2:4],step*world,
      step*transpose(Quat.right_jacobian_exact(step*angularVelocity))*(0.5*exponentialAdjoint[2:4]));
  end ambientPullBack;

  function tangentPullBack "Evaluate the same pullback directly in six pose coordinates"
    input Real q[4];
    input Real angularVelocity[3];
    input Real seed[6];
    input Real step;
    output Real adjoint[12];
  protected
    Real linearization[3,3,3];
    Real adjoints[2,6];
  algorithm
    linearization := Sensitivity.atStep(q,angularVelocity,step);
    adjoints := Sensitivity.pullBack(linearization,step,seed);
    adjoint := cat(1,adjoints[1,:],adjoints[2,:]);
  end tangentPullBack;

  partial model Inputs
    constant Real step = 0.03;
    Real x[12](each start=0,each fixed=true);
    Real q[4];
    Real angularVelocity[3];
    Real seed[6];
  equation
    q = Quat.exp_map({0.6,0.1,-1.2}+x[1:3]);
    angularVelocity = {-0.4,1.4,0.8}+x[4:6];
    seed = {0.3,0.2,-0.5,0.1,-0.9,0.4}+x[7:12];
  end Inputs;

  model Tangent
    extends Inputs;
  equation
    der(x) = tangentPullBack(q,angularVelocity,seed,step);
  end Tangent;

  model Ambient
    extends Inputs;
  equation
    der(x) = ambientPullBack(q,angularVelocity,seed,step);
  end Ambient;
end FloatingAdjointBench;
