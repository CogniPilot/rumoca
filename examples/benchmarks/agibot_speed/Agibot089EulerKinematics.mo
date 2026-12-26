// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation
// Arithmetic order adapted from MuJoCo Warp 4.1.0, forward.py, derivative.py, math.py, and util_misc.py.
// Copyright 2025 The Newton Developers.
model Agibot089EulerKinematics "Scalar, joint, and world updates in the SONIC 089 Euler step"
  import Rumoca.Benchmarks.MuJoCo.Warp.Integration;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function dampingDerivative
    input Real linear, polynomial[2], speed;
    output Real derivative;
  protected
    Real absoluteSpeed, linearAndQuadratic;
  algorithm
    absoluteSpeed := abs(speed);
    linearAndQuadratic := fusedMultiplyAdd(2*polynomial[1], absoluteSpeed, linear);
    derivative := fusedMultiplyAdd(3*polynomial[2]*absoluteSpeed, absoluteSpeed, linearAndQuadratic);
  end dampingDerivative;

  function scaleActuatorDamping
    input Real dampingGear[2] "Linear damping coefficient and gear ratio";
    output Real scaled;
  algorithm
    scaled := (dampingGear[1]*dampingGear[2])*dampingGear[2];
  end scaleActuatorDamping;

  function scaleActuatorDampingPoly
    input Real coefficients[2], gear;
    output Real scaled[2];
  algorithm
    scaled := (coefficients*gear)*gear;
  end scaleActuatorDampingPoly;

  function accumulateActuatorDamping
    input Real dampingGear[2] "Linear damping coefficient and gear ratio";
    input Real accumulated;
    output Real total;
  algorithm
    total := fusedMultiplyAdd(dampingGear[1]*dampingGear[2], dampingGear[2], accumulated);
  end accumulateActuatorDamping;

  function accumulateActuatorDampingPoly
    input Real coefficients[2], gear, accumulated[2];
    output Real total[2];
  algorithm
    total := {fusedMultiplyAdd(coefficients[1]*gear, gear, accumulated[1]),
              fusedMultiplyAdd(coefficients[2]*gear, gear, accumulated[2])};
  end accumulateActuatorDampingPoly;

  function totalJointDampingPoly
    input Real actuator[2], joint[2];
    output Real total[2];
  algorithm
    total := actuator + joint;
  end totalJointDampingPoly;

  function nextVelocity
    input Real velocity, acceleration, stepSize, scale;
    output Real next;
  algorithm
    next := fusedMultiplyAdd(scale*acceleration, stepSize, velocity);
  end nextVelocity;

  function translateJoint
    input Real position[3], velocity[3], stepSize, scale;
    output Real next[3];
  algorithm
    for axis in 1:3 loop
      next[axis] := fusedMultiplyAdd(stepSize, scale*velocity[axis], position[axis]);
    end for;
  end translateJoint;

  function scaleAngularVelocity
    input Real velocity[3], scale;
    output Real scaled[3];
  algorithm
    scaled := velocity*scale;
  end scaleAngularVelocity;

  function rotateJoint
    input Real orientation[4], velocity[3], stepSize, scale;
    output Real next[4];
  algorithm
    next := Integration.integrateQuaternion(orientation, scaleAngularVelocity(velocity, scale), stepSize);
  end rotateJoint;

  function advanceScalarJoint
    input Real state[4] "Position, velocity, step size, and velocity scale";
    output Real next;
  algorithm
    next := fusedMultiplyAdd(state[3]*state[2], state[4], state[1]);
  end advanceScalarJoint;

  function nextJoint
    input Real position[7], velocity[6], stepSize, scale;
    input Integer jointType;
    output Real next[7];
  algorithm
    next := position;
    if jointType == 0 then
      next[1:3] := translateJoint(position[1:3], velocity[1:3], stepSize, scale);
      next[4:7] := rotateJoint(position[4:7], velocity[4:6], stepSize, scale);
    elseif jointType == 1 then
      next[1:4] := rotateJoint(position[1:4], velocity[1:3], stepSize, scale);
    else
      next[1] := advanceScalarJoint({position[1], velocity[1], stepSize, scale});
    end if;
  end nextJoint;

  function addScalars
    input Real left, right;
    output Real next;
  algorithm
    next := left + right;
  end addScalars;

  function dampingDiagonal
    input Real inputs[3] "Inertia diagonal, step size, and damping derivative";
    output Real next;
  algorithm
    next := Integration.dampedDiagonal(inputs[1], inputs[2], inputs[3]);
  end dampingDiagonal;

  function implicitfastMassEntry
    "Rigid, fixed-gain direct motors have no actuation velocity derivative"
    input Real inertia, stepSize, linear, polynomial[2], speed;
    input Boolean diagonal;
    output Real next;
  protected
    Real forceDerivative;
  algorithm
    forceDerivative := if diagonal then -dampingDerivative(linear, polynomial, speed) else 0;
    next := fusedMultiplyAdd(-stepSize, forceDerivative, inertia);
  end implicitfastMassEntry;

  input Real position[7] = zeros(7);
  input Real velocity[6] = zeros(6);
  input Real acceleration = 0;
  input Real stepSize = 0.005;
  input Real scale = 1;
  input Real simTime = 0;
  input Real jointDamping = 0;
  input Real polynomialDamping[2] = zeros(2);
  input Real actuatorDamping[3] = zeros(3), gear = 1;
  input Real inertiaDiagonal = 1;
  input Boolean diagonal = true;
  input Real derivative = 0;
  input Integer jointType = 3;
  output Real steppedVelocity = nextVelocity(velocity[1], acceleration, stepSize, scale);
  output Real steppedPosition[7] = nextJoint(position, velocity, stepSize, scale, jointType);
  output Real steppedTime = addScalars(simTime, stepSize);
  output Real dampingSlope = dampingDerivative(jointDamping, polynomialDamping, velocity[1]);
  output Real scaledDamping = scaleActuatorDamping({actuatorDamping[1], gear});
  output Real scaledDampingPoly[2] = scaleActuatorDampingPoly(actuatorDamping[2:3], gear);
  output Real accumulatedDamping = accumulateActuatorDamping({actuatorDamping[1], gear}, scaledDamping);
  output Real accumulatedDampingPoly[2] = accumulateActuatorDampingPoly(actuatorDamping[2:3], gear, scaledDampingPoly);
  output Real combinedDamping = addScalars(accumulatedDamping, jointDamping);
  output Real combinedDampingPoly[2] = totalJointDampingPoly(accumulatedDampingPoly, polynomialDamping);
  output Real dampedMass = dampingDiagonal({inertiaDiagonal, stepSize, derivative});
  output Real implicitfastMass = implicitfastMassEntry(
    inertiaDiagonal, stepSize, jointDamping, polynomialDamping, velocity[1], diagonal);
end Agibot089EulerKinematics;
