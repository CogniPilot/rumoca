// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model NativePlaneSphereEuler "MicroDuck native Euler benchmark with a fixed plane and an attached sphere"
  import Rumoca.Benchmarks.MuJoCo.Native.Primal;

  function evaluateStep
    import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;
    import Rumoca.Benchmarks.MuJoCo.Native.Kinematics;
    import Rumoca.Benchmarks.MuJoCo.Native.PlaneSphere;
    import Rumoca.Benchmarks.MuJoCo.Native.ContactRows;
    import Rumoca.Benchmarks.MuJoCo.Native.Quaternion;

    input Real position[22], velocity[21], referencePosition[22], previous[21];
    input Real localPosition[17, 3], localOrientation[17, 4];
    input Real localCenter[17, 3], localPrincipalOrientation[17, 4];
    input Real localAnchor[16, 3], localAxis[16, 3];
    input Real bodyMass[17], subtreeMass[17], principalInertia[17, 3], inverseWeight[17];
    input Real armature[21], gravity[3], damping[21], applied[21], actuator[21];
    input Real planePosition[3], planeOrientation[4], sphereOffset[3], radius;
    input Real margin, gap, friction[5], solref[2], solimp[5], impedanceRatio;
    input Real solrefFriction[2];
    input Real tolerance, searchTolerance, stepSize, simulationTime;
    input Integer frameAlignment[17], sphereBody, sphereAlignment, contactDimension;
    input Integer iterationLimit, evaluationLimit;
    input Boolean collisionEnabled, referenceSafe, implicitDamping, elliptic, useNewton;
    output Real sphereCenter[3], distance, contactPoint[3], contactFrame[3, 3];
    output Integer contactCount, activeRows;
    output Real jacobian[ContactRows.rowCount(contactDimension, elliptic), 21];
    output Real rowVelocity[size(jacobian, 1)], referenceAcceleration[size(jacobian, 1)];
    output Real inverseRegularization[size(jacobian, 1)], regularization[size(jacobian, 1)];
    output Real mass[156], factor[156], inverseDiagonal[21], bias[21], smoothForce[21], smoothAcceleration[21];
    output Real smoothResidual[size(jacobian, 1)], acceleration[21], force[size(jacobian, 1)], generalizedForce[21];
    output Integer iterations;
    output Real nextPosition[22], nextVelocity[21], nextTime;
  protected
    Real bodyPosition[17, 3], bodyRotation[17, 3, 3], inertialPosition[17, 3], center[17, 3], axes[21, 6];
    Real resolvedFriction[5], paddedFriction[9], coneFriction[max(1, size(jacobian, 1) - 1)], mu;
    Boolean contactActive;
  algorithm
    (bodyPosition,, bodyRotation, inertialPosition,,,,, center,, axes,,,, mass, factor,
      inverseDiagonal, bias,,, smoothForce, smoothAcceleration) :=
      NativeSmoothDynamics.evaluate(position, velocity, referencePosition, localPosition, localOrientation,
        localCenter, localPrincipalOrientation, localAnchor, localAxis, bodyMass, subtreeMass, principalInertia,
        armature, gravity, damping, applied, actuator, frameAlignment);
    if collisionEnabled then
      sphereCenter := Kinematics.attachedPosition(bodyPosition[sphereBody, :], bodyRotation[sphereBody, :, :],
        inertialPosition[sphereBody, :], sphereOffset, sphereAlignment);
      (contactCount, distance, contactPoint, contactFrame) := PlaneSphere.query(planePosition,
        Quaternion.rotationMatrix(Quaternion.compose({1, 0, 0, 0}, planeOrientation)),
        sphereCenter, radius, margin, gap);
    else
      sphereCenter := zeros(3);
      contactCount := 0;
      distance := 0;
      contactPoint := zeros(3);
      contactFrame := zeros(3, 3);
    end if;
    contactActive := contactCount > 0 and distance < margin;
    activeRows := if contactActive then size(jacobian, 1) else 0;
    if contactActive then
      (jacobian, rowVelocity, referenceAcceleration, inverseRegularization, regularization,
        resolvedFriction, mu) :=
        ContactRows.assemble(axes, velocity, Layout.bodyAffects[1, :], Layout.bodyAffects[sphereBody, :],
          center[1, :], center[Layout.bodyRoot[sphereBody], :], contactPoint, contactFrame, distance, margin,
          friction, solref, solimp, impedanceRatio, inverseWeight[1], inverseWeight[sphereBody], stepSize,
          referenceSafe, contactDimension, elliptic, solrefFriction);
    else
      jacobian := zeros(size(jacobian, 1), 21);
      rowVelocity := zeros(size(jacobian, 1));
      referenceAcceleration := zeros(size(jacobian, 1));
      inverseRegularization := zeros(size(jacobian, 1));
      regularization := zeros(size(jacobian, 1));
      resolvedFriction := zeros(5);
      mu := 0;
    end if;
    paddedFriction := cat(1, resolvedFriction, zeros(4));
    coneFriction := paddedFriction[1:size(coneFriction, 1)];
    (smoothResidual, acceleration, force, generalizedForce, iterations, nextPosition, nextVelocity, nextTime) :=
      NativeEulerReplay.advance(position, velocity, previous, damping, mass, factor, inverseDiagonal, smoothForce,
        smoothAcceleration, jacobian, referenceAcceleration, inverseRegularization, regularization, tolerance,
        searchTolerance, stepSize, simulationTime, iterationLimit, evaluationLimit, contactActive, implicitDamping,
        elliptic and contactDimension > 1, coneFriction, mu, useNewton);
  end evaluateStep;

  input Real position[22], velocity[21], referencePosition[22], previous[21];
  input Real localPosition[17, 3], localOrientation[17, 4];
  input Real localCenter[17, 3], localPrincipalOrientation[17, 4];
  input Real localAnchor[16, 3], localAxis[16, 3];
  input Real bodyMass[17], subtreeMass[17], principalInertia[17, 3], inverseWeight[17];
  input Real armature[21], gravity[3], damping[21], applied[21], actuator[21];
  input Real planePosition[3], planeOrientation[4], sphereOffset[3], radius;
  input Real margin, gap, friction[5], solref[2], solimp[5], impedanceRatio;
  input Real solrefFriction[2](each start = 0);
  input Real tolerance, searchTolerance, stepSize, simulationTime;
  input Integer frameAlignment[17], sphereAlignment;
  parameter Integer sphereBody(min = 2, max = 17) = 7 annotation(Evaluate = true);
  parameter Integer contactDimension = 3 "MuJoCo contact dimension, one of 1, 3, 4, or 6"
    annotation(Evaluate = true);
  parameter Boolean elliptic = false "Use the native elliptic cone" annotation(Evaluate = true);
  final parameter Integer rows = Rumoca.Benchmarks.MuJoCo.Native.ContactRows.rowCount(contactDimension, elliptic)
    annotation(Evaluate = true);
  parameter Integer iterationLimit = 24 annotation(Evaluate = true);
  parameter Integer evaluationLimit = 56 annotation(Evaluate = true);
  parameter Primal.Method solver = Primal.Method.Newton annotation(Evaluate = true);
  input Boolean collisionEnabled(start = false), referenceSafe(start = true), implicitDamping(start = true);
  output Real sphereCenter[3], distance, contactPoint[3], contactFrame[3, 3];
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
        sample(gap), sample(friction), sample(solref), sample(solimp), sample(impedanceRatio), sample(solrefFriction),
        sample(tolerance), sample(searchTolerance), sample(stepSize), sample(simulationTime), sample(frameAlignment),
        sphereBody, sample(sphereAlignment), contactDimension, iterationLimit, evaluationLimit, sample(collisionEnabled),
        sample(referenceSafe), sample(implicitDamping), elliptic, useNewton);
  end when;
end NativePlaneSphereEuler;
