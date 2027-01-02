// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Tests;
package MicroduckSceneTests "In-model contact and load sampling for the articulated MicroDuck"
  import A = RumPakStd.Entities.Microduck.ArticulatedMechanics;
  import Scene = RumPakStd.Entities.Microduck.SceneQuery;

  function sampleRamp "Four sole samples per foot against a finite workshop incline"
    extends Scene.queryScene;
    input Real slope "Rise per metre along world x";
    input Boolean support;
    input Real verticalLoad(unit="N") "Additional upward world force on the trunk";
  protected
    constant Integer feet[2] = {6,16};
    constant Real soleCenter[3] = {0,-0.0238146,-0.0140852};
    constant Real corners[4,2] = [-0.035,-0.02; -0.035,0.02; 0.035,-0.02; 0.035,0.02];
    Real n[3];
    Real arm[3];
    Real mirror;
    Integer owner;
    Rumoca.Collision.ContactPoint witness;
  algorithm
    count := 0;
    point := zeros(size(suppliedPoint,1),3);
    normal := zeros(size(suppliedPoint,1),3);
    gap := zeros(size(suppliedPoint,1));
    body := fill(1,size(suppliedPoint,1));
    effort := suppliedEffort;
    effort[3] := effort[3] + verticalLoad;
    if support then
      n := {-slope,0,1}/sqrt(1+slope*slope);
      for side in 1:2 loop
        owner := feet[side];
        mirror := if side == 1 then 1 else -1;
        for corner in 1:4 loop
          arm := bodyRotation[owner,:,:]*(soleCenter + mirror*{-corners[corner,1],0,corners[corner,2]});
          witness := Rumoca.Collision.planeSphere(zeros(3),n,bodyPosition[owner,:],arm,0.003);
          if witness.gap < 0 and abs(witness.armB[1]) < 1.2 and abs(witness.armB[2]) < 0.6 then
            assert(count < size(point,1),"Ramp contact capacity exhausted");
            count := count + 1;
            point[count,:] := bodyPosition[owner,:] + witness.armA - 0.5*witness.gap*n;
            normal[count,:] := n;
            gap[count] := witness.gap;
            body[count] := owner;
          end if;
        end for;
      end for;
    end if;
  end sampleRamp;

  model WorkshopRamp "Drop the MicroDuck onto a finite sloped work surface"
    parameter Real slope = 0.16;
    parameter Real friction = 0.85;
    parameter Real spawnHeight(unit="m") = 0.152;
    parameter Real spawnX(unit="m") = 0;
    input Real verticalLoad(unit="N") = 0;
    input Boolean support = true;
    final parameter Real angle = atan(slope);
    extends RumPakStd.Entities.Microduck.ArticulatedPlant(
      redeclare function sampleScene = sampleRamp(slope=slope,support=support,verticalLoad=verticalLoad),
      contactCapacity=8, initialPosition=cat(1,
        {spawnX,0,spawnHeight,cos(angle/2),0,-sin(angle/2),0},A.home),
      gravity={0,0,-8.5}, frictionCoefficient=friction, useSparseInertia=true,
      final useConstraintDryFriction=true, final useConstraintJointLimits=true);
    annotation(experiment(StopTime=0.2,Interval=0.005));
  end WorkshopRamp;

  model RampContact "The composed sampled step observes the inclined work surface"
    extends WorkshopRamp;
  equation
    assert(solverConverged,"The inclined workshop scene must converge");
    assert(noEvent(time < 0.12 or time > 0.15 or contactCount > 0),
      "The sampled articulated step must apply the scene's sole contacts after touchdown");
    annotation(experiment(StopTime=0.2,Interval=0.005));
  end RampContact;

  function shiftedConstraintSolve "Identify a redeclared solver in the plant's published acceleration"
    extends Rumoca.Collision.UnilateralSolver.Solve;
  algorithm
    (acceleration,force,converged) := Rumoca.Collision.UnilateralSolver.solve(
      mass,jacobian,regularization,reference,free,tolerance,maxIterations,
      frictionLimit,warmAcceleration,lineSearchTolerance,scaledTolerance);
    acceleration[1] := 1;
  end shiftedConstraintSolve;

  model SelectedSolvers "Select the contact and integration methods on the articulated plant"
    extends WorkshopRamp(
      redeclare function solveConstraints = shiftedConstraintSolve,
      redeclare function integrateVelocity = Rumoca.MultiBodyLie.Integration.semiImplicitEulerVelocity);
  equation
    when sample(0.0075,1) then
      assert(abs(acceleration[1] - 1) < 1e-12,
        "The articulated plant must use its redeclared constraint solve");
      assert(abs(velocity[1] - 0.005) < 1e-12,
        "The articulated plant must advance with its redeclared velocity integrator");
    end when;
    annotation(experiment(StopTime=0.015,Interval=0.005));
  end SelectedSolvers;

  model ForceEulerStep "Impulse and damping conventions used by the reference integration method"
    import Integration = Rumoca.MultiBodyLie.Integration;
    output Real dense[1] = Integration.dampedForceEulerVelocity(1,1,{{2}},{2},{1,2},{1},
      {3},{8},{4},{6},0.5,false);
    output Real sparse[1] = Integration.dampedForceEulerVelocity(1,1,{{2}},{2},{1,2},{1},
      {3},{8},{4},{6},0.5,true);
    output Real undamped[1] = Integration.dampedForceEulerVelocity(1,1,{{2}},{2},{1,2},{1},
      {3},{8},{4},{0},0.5,true);
  initial equation
    assert(abs(dense[1] - 3.4) < 1e-14, "The dense solve must use the assembled force");
    assert(abs(sparse[1] - 3.4) < 1e-14, "The sparse solve must use the assembled force");
    assert(abs(undamped[1] - 7) < 1e-14, "Without damping use the supplied acceleration");
  end ForceEulerStep;
  annotation(Documentation(info="<html>
<p>Start with <code>WorkshopRamp</code> for a finite sloping surface. <code>RampContact</code>
checks whether the sampled plant sees the incline. Use <code>ForceEulerStep</code> to isolate
impulse and damping conventions.</p>
</html>"));
end MicroduckSceneTests;
