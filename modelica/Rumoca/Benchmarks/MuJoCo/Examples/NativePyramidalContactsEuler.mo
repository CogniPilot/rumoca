// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model NativePyramidalContactsEuler "MicroDuck native Euler replay with ordered plane-sphere pairs"
  import Rumoca.Benchmarks.MuJoCo.Native.Primal;

  function evaluateStep
    import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;
    import Rumoca.Benchmarks.MuJoCo.Native.ContactRows;
    import Rumoca.Benchmarks.MuJoCo.Native.Kinematics;
    import Rumoca.Benchmarks.MuJoCo.Native.PlaneSphere;
    import Rumoca.Benchmarks.MuJoCo.Native.Quaternion;

    input Real position[22], velocity[21], referencePosition[22], previous[21];
    input Real localPosition[17, 3], localOrientation[17, 4];
    input Real localCenter[17, 3], localPrincipalOrientation[17, 4];
    input Real localAnchor[16, 3], localAxis[16, 3];
    input Real bodyMass[17], subtreeMass[17], principalInertia[17, 3], inverseWeight[17];
    input Real armature[21], gravity[3], damping[21], applied[21], actuator[21];
    input Real planePosition[3], planeOrientation[4], sphereOffset[:, 3];
    input Real radius[size(sphereOffset, 1)], margin[size(sphereOffset, 1)], gap[size(sphereOffset, 1)];
    input Real friction[size(sphereOffset, 1), 5], solref[size(sphereOffset, 1), 2], solimp[size(sphereOffset, 1), 5];
    input Real impedanceRatio, tolerance, searchTolerance, stepSize, simulationTime;
    input Integer frameAlignment[17], sphereBody[size(sphereOffset, 1)], sphereAlignment[size(sphereOffset, 1)];
    input Integer contactDimension, iterationLimit, evaluationLimit;
    input Boolean collisionEnabled, referenceSafe, implicitDamping, useNewton;
    output Real sphereCenter[size(sphereOffset, 1), 3], distance[size(sphereOffset, 1)];
    output Real contactPoint[size(sphereOffset, 1), 3], contactFrame[size(sphereOffset, 1), 3, 3];
    output Integer contactCount, activeRows;
    output Real jacobian[size(sphereOffset, 1)*ContactRows.rowCount(contactDimension), 21];
    output Real rowVelocity[size(jacobian, 1)], referenceAcceleration[size(jacobian, 1)];
    output Real inverseRegularization[size(jacobian, 1)], regularization[size(jacobian, 1)];
    output Real mass[156], factor[156], inverseDiagonal[21], bias[21], smoothForce[21], smoothAcceleration[21];
    output Real smoothResidual[size(jacobian, 1)], acceleration[21], force[size(jacobian, 1)], generalizedForce[21];
    output Integer iterations;
    output Real nextPosition[22], nextVelocity[21], nextTime;
  protected
    Integer pairs = size(sphereOffset, 1);
    Integer body;
    Real bodyPosition[17, 3], bodyRotation[17, 3, 3], inertialPosition[17, 3], center[17, 3], axes[21, 6];
    Real rootCenter[pairs, 3], weight[pairs];
    Boolean affects[pairs, 21];
  algorithm
    (bodyPosition,, bodyRotation, inertialPosition,,,,, center,, axes,,,, mass, factor,
      inverseDiagonal, bias,,, smoothForce, smoothAcceleration) :=
      NativeSmoothDynamics.evaluate(position, velocity, referencePosition, localPosition, localOrientation,
        localCenter, localPrincipalOrientation, localAnchor, localAxis, bodyMass, subtreeMass, principalInertia,
        armature, gravity, damping, applied, actuator, frameAlignment);
    sphereCenter := zeros(pairs, 3);
    rootCenter := zeros(pairs, 3);
    weight := zeros(pairs);
    affects := fill(false, pairs, 21);
    if collisionEnabled then
      for pair in 1:pairs loop
        body := sphereBody[pair];
        sphereCenter[pair, :] := Kinematics.attachedPosition(bodyPosition[body, :], bodyRotation[body, :, :],
          inertialPosition[body, :], sphereOffset[pair, :], sphereAlignment[pair]);
        rootCenter[pair, :] := center[Layout.bodyRoot[body], :];
        weight[pair] := inverseWeight[body];
        affects[pair, :] := Layout.bodyAffects[body, :];
      end for;
    end if;
    (distance, contactPoint, contactFrame, contactCount, activeRows, jacobian, rowVelocity,
      referenceAcceleration, inverseRegularization, regularization) := PlaneSphere.pyramidalRows(planePosition,
        Quaternion.rotationMatrix(Quaternion.compose({1, 0, 0, 0}, planeOrientation)), sphereCenter,
        radius, margin, gap, axes, velocity, affects, rootCenter, weight, contactDimension,
        friction, solref, solimp, impedanceRatio, stepSize, referenceSafe, collisionEnabled);
    (smoothResidual, acceleration, force, generalizedForce, iterations, nextPosition, nextVelocity, nextTime) :=
      NativeEulerReplay.advance(position, velocity, previous, damping, mass, factor, inverseDiagonal, smoothForce,
        smoothAcceleration, jacobian, referenceAcceleration, inverseRegularization, regularization, tolerance,
        searchTolerance, stepSize, simulationTime, iterationLimit, evaluationLimit, activeRows, implicitDamping,
        useNewton = useNewton);
  end evaluateStep;

  parameter Integer sphereBody[:] = {7, 13} "Sphere bodies in native pair order" annotation(Evaluate = true);
  final parameter Integer pairs = size(sphereBody, 1) annotation(Evaluate = true);
  parameter Integer contactDimension = 3 "Common MuJoCo contact dimension" annotation(Evaluate = true);
  final parameter Integer rowsPerContact = Rumoca.Benchmarks.MuJoCo.Native.ContactRows.rowCount(contactDimension)
    annotation(Evaluate = true);
  final parameter Integer rows = pairs*rowsPerContact annotation(Evaluate = true);
  parameter Integer iterationLimit = 24 annotation(Evaluate = true);
  parameter Integer evaluationLimit = 56 annotation(Evaluate = true);
  parameter Primal.Method solver = Primal.Method.Newton annotation(Evaluate = true);
  input Real position[22], velocity[21], referencePosition[22], previous[21];
  input Real localPosition[17, 3], localOrientation[17, 4];
  input Real localCenter[17, 3], localPrincipalOrientation[17, 4];
  input Real localAnchor[16, 3], localAxis[16, 3];
  input Real bodyMass[17], subtreeMass[17], principalInertia[17, 3], inverseWeight[17];
  input Real armature[21], gravity[3], damping[21], applied[21], actuator[21];
  input Real planePosition[3], planeOrientation[4], sphereOffset[pairs, 3];
  input Real radius[pairs], margin[pairs], gap[pairs], friction[pairs, 5], solref[pairs, 2], solimp[pairs, 5];
  input Real impedanceRatio, tolerance, searchTolerance, stepSize, simulationTime;
  input Integer frameAlignment[17], sphereAlignment[pairs];
  input Boolean collisionEnabled(start = false), referenceSafe(start = true), implicitDamping(start = true);
  output Real sphereCenter[pairs, 3], distance[pairs], contactPoint[pairs, 3], contactFrame[pairs, 3, 3];
  output Integer contactCount, activeRows;
  output Real jacobian[rows, 21], rowVelocity[rows], referenceAcceleration[rows];
  output Real inverseRegularization[rows], regularization[rows];
  output Real mass[156], factor[156], inverseDiagonal[21], bias[21], smoothForce[21], smoothAcceleration[21];
  output Real smoothResidual[rows], acceleration[21], force[rows], generalizedForce[21];
  output Integer iterations;
  output Real nextPosition[22], nextVelocity[21], nextTime;
protected
  final parameter Boolean useNewton = solver == Primal.Method.Newton annotation(Evaluate = true);
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (sphereCenter, distance, contactPoint, contactFrame, contactCount, activeRows, jacobian, rowVelocity,
      referenceAcceleration, inverseRegularization, regularization, mass, factor, inverseDiagonal, bias,
      smoothForce, smoothAcceleration, smoothResidual, acceleration, force, generalizedForce, iterations,
      nextPosition, nextVelocity, nextTime) =
      evaluateStep(sample(position), sample(velocity), sample(referencePosition), sample(previous),
        sample(localPosition), sample(localOrientation), sample(localCenter), sample(localPrincipalOrientation),
        sample(localAnchor), sample(localAxis), sample(bodyMass), sample(subtreeMass), sample(principalInertia),
        sample(inverseWeight), sample(armature), sample(gravity), sample(damping), sample(applied), sample(actuator),
        sample(planePosition), sample(planeOrientation), sample(sphereOffset), sample(radius), sample(margin),
        sample(gap), sample(friction), sample(solref), sample(solimp), sample(impedanceRatio),
        sample(tolerance), sample(searchTolerance), sample(stepSize), sample(simulationTime), sample(frameAlignment),
        sphereBody, sample(sphereAlignment), contactDimension, iterationLimit, evaluationLimit,
        sample(collisionEnabled), sample(referenceSafe), sample(implicitDamping), useNewton);
  end when;

  annotation(Documentation(info = "<html>
<p>Replay one native MuJoCo Euler step for MicroDuck with ordered plane&ndash;sphere pairs.
Supply the pairs in native collision order. The geometry outputs are packed through
<code>contactCount</code> and the constraint outputs are packed through <code>activeRows</code>.
A contact in the gap contributes geometry and no constraint rows.</p>
<p>Set <code>solver</code> to select Newton or conjugate gradient.</p>
</html>"));
end NativePyramidalContactsEuler;
