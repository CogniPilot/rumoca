// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
package FloatingGeometryTests "Differentials and geometric integration of floating bodies"
  import Integration = Rumoca.MultiBodyLie.Integration;
  import Sensitivity = Rumoca.MultiBodyLie.FloatingStepSensitivity;
  import FreeBody = Rumoca.MultiBodyLie.FreeRigidBody;
  import Rotation = Rumoca.LieGroups.SO3.Quat;
  import Pose = Rumoca.LieGroups.SE3.Quat;

  model PositionSensitivity "Check right-trivialized JVP and VJP against independent pose evaluations"
    parameter Real step(unit="s") = 0.03;
    parameter Real difference = 1e-5;
    constant Real direction[8] = {0.1,-0.4,0.7,0.3,-0.5,0.2,0.8,0.4};
    constant Real rateDirection[8] = {-0.6,0.3,0.2,0.7,-0.4,0.9,-0.1,0.4};
    constant Real nextSeed[8] = {0.2,-0.7,0.3,0.8,0.1,-0.5,-0.1,0.7};
    Real position[9];
    Real velocity[8];
    Real nextPosition[9];
    Real plus[9];
    Real minus[9];
    Real reference[8];
    Real pushed[8];
    Real flipped[8];
    Real adjoints[2,8];
    Real directionalError;
    Real adjointError;
    Real linearization[3,3,3];
    Real oppositeQuaternion[3,3,3];
  equation
    position = cat(1,{0.7,-1.1,0.6},Rotation.exp_map({0.6,0.1+time,-1.2}),{0.1,0.9});
    velocity = {0.7,-1.5,2.5,0.1+time,-1.4,0.8,0.3,0.2};
    nextPosition = Integration.floatingPositionStep(position,velocity,step);
    linearization = Sensitivity.atStep(position[4:7],velocity[4:6],step);
    oppositeQuaternion = Sensitivity.atStep(-position[4:7],velocity[4:6],step);
    pushed = Sensitivity.pushForward(linearization,step,direction,rateDirection);
    flipped = Sensitivity.pushForward(oppositeQuaternion,step,direction,rateDirection);
    adjoints = Sensitivity.pullBack(linearization,step,nextSeed);
    plus = Integration.floatingPositionStep(
      cat(1,Pose.product(position[1:7],Pose.exp_map(difference*direction[1:6])),
        position[8:9]+difference*direction[7:8]),velocity+difference*rateDirection,step);
    minus = Integration.floatingPositionStep(
      cat(1,Pose.product(position[1:7],Pose.exp_map(-difference*direction[1:6])),
        position[8:9]-difference*direction[7:8]),velocity-difference*rateDirection,step);
    reference = cat(1,
      Pose.log_map(Pose.product(Pose.inverse(nextPosition[1:7]),plus[1:7]))
      - Pose.log_map(Pose.product(Pose.inverse(nextPosition[1:7]),minus[1:7])),
      plus[8:9]-minus[8:9])/(2*difference);
    directionalError = max(abs(reference-pushed));
    adjointError = abs(nextSeed*reference-(adjoints[1,:]*direction+adjoints[2,:]*rateDirection));
    assert(directionalError < 1e-8 and adjointError < 1e-8,
      "Tangent and adjoint products must agree with the central Lie-group difference");
    assert(max(abs(pushed-flipped)) < 1e-14,"Quaternion sign must not affect physical derivatives");
    annotation(experiment(StartTime=0,StopTime=0.05,Interval=0.01));
  end PositionSensitivity;

  model TorqueFree "Measure energy and world angular momentum in a triaxial free spin"
    constant Real principal[3] = {2,3,4};
    constant Real initialAngularVelocity[3] = {0.9,1.1,-0.5};
    constant Real initialOrientation[4] = {1,0,0,0};
    final parameter Real step(unit="s") = 0.025;
    final parameter Integer steps = 600;
    Real eulerEnergyDrift;
    Real eulerMomentumDrift;
    Real variationalEnergyDrift;
    Real variationalMomentumDrift;
    Real reversalError;
  protected
    function errors
      input Real principal[3];
      input Real angularVelocity[3];
      input Real orientation[4];
      input Real step;
      input Integer steps;
      output Real drift[5];
    protected
      Real initialMomentum[3];
      Real worldMomentum[3];
      Real energy;
      Real eulerAngular[3];
      Real eulerOrientation[4];
      Real geometricMomentum[3];
      Real geometricOrientation[4];
      Real backMomentum[3];
      Real backOrientation[4];
      Real legendreLeft[3,3];
      Real legendreRight[3,3];
      Real increment[3,3];
      Real discreteInertia[3,3];
      Boolean accepted;
    algorithm
      initialMomentum := principal .* angularVelocity;
      worldMomentum := Rotation.rotate(orientation,initialMomentum);
      energy := (initialMomentum*angularVelocity)/2;
      eulerAngular := angularVelocity;
      eulerOrientation := orientation;
      geometricMomentum := initialMomentum;
      geometricOrientation := orientation;
      drift := zeros(5);
      (backOrientation,backMomentum,accepted) := FreeBody.variationalStep(
        orientation,initialMomentum,principal,4/max(abs(angularVelocity)));
      assert(not accepted and max(abs(backMomentum-initialMomentum)) == 0
        and max(abs(backOrientation-orientation)) == 0,"An oversize step must leave the input untouched");
      for k in 1:steps loop
        eulerAngular := eulerAngular + step*(cross(principal .* eulerAngular,eulerAngular) ./ principal);
        eulerOrientation := Integration.bodyAngularStep(eulerOrientation,eulerAngular,step);
        (geometricOrientation,geometricMomentum,accepted) := FreeBody.variationalStep(
          geometricOrientation,geometricMomentum,principal,step);
        assert(accepted,"Expected a solution on the local rotation branch");
        drift[1] := max(drift[1],abs((eulerAngular*(principal .* eulerAngular))/2-energy)/energy);
        drift[2] := max(drift[2],sqrt(sum((Rotation.rotate(eulerOrientation,principal .* eulerAngular)
          -worldMomentum).^2))/sqrt(sum(worldMomentum.^2)));
        drift[3] := max(drift[3],abs((geometricMomentum*(geometricMomentum ./ principal))/2-energy)/energy);
        drift[4] := max(drift[4],sqrt(sum((Rotation.rotate(geometricOrientation,geometricMomentum)
          -worldMomentum).^2))/sqrt(sum(worldMomentum.^2)));
        if k == 1 then
          increment := transpose(Rotation.to_DCM(orientation))*Rotation.to_DCM(geometricOrientation);
          discreteInertia := diagonal(fill(sum(principal)/2,3)-principal);
          legendreLeft := step*Rotation.wedge(initialMomentum);
          legendreRight := increment*discreteInertia-discreteInertia*transpose(increment);
          assert(max(abs(legendreLeft-legendreRight)) < 1e-12,
            "The increment must satisfy the discrete Legendre equation");
          (backOrientation,backMomentum,accepted) := FreeBody.variationalStep(
            geometricOrientation,geometricMomentum,principal,-step);
          assert(accepted,"The reverse step must converge");
          drift[5] := max(max(abs(backOrientation-orientation)),max(abs(backMomentum-initialMomentum)));
        end if;
      end for;
    end errors;
    Real drift[5];
  equation
    drift = errors(principal,initialAngularVelocity,initialOrientation,step,steps);
    eulerEnergyDrift = drift[1];
    eulerMomentumDrift = drift[2];
    variationalEnergyDrift = drift[3];
    variationalMomentumDrift = drift[4];
    reversalError = drift[5];
    assert(variationalEnergyDrift < 1e-8 and variationalEnergyDrift < eulerEnergyDrift/1000 and
      variationalMomentumDrift < 1e-10 and variationalMomentumDrift < eulerMomentumDrift/1000,
      "The variational step must improve preservation of both invariants");
    assert(reversalError < 1e-11,"The symmetric step must be reversible");
    annotation(experiment(StartTime=0,StopTime=0.01,Interval=0.01));
  end TorqueFree;
  annotation(Documentation(info="<html>
<p>Use
<a href=\"modelica://Rumoca.Tests.FloatingGeometryTests.PositionSensitivity\">PositionSensitivity</a>
to compare forward and reverse derivatives. For integration error, inspect energy and world
angular momentum during
<a href=\"modelica://Rumoca.Tests.FloatingGeometryTests.TorqueFree\">TorqueFree</a>.</p>
</html>"));
end FloatingGeometryTests;
