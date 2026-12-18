// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model NativeSmoothDynamics "MicroDuck native smooth dynamics from generalized state"
  function evaluate
    import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;
    import Rumoca.Benchmarks.MuJoCo.Native.Kinematics;
    import Rumoca.Benchmarks.MuJoCo.Native.SpatialGeometry;
    import Rumoca.Benchmarks.MuJoCo.Native.RigidBody;

    input Real position[22], velocity[21], referencePosition[22];
    input Real localPosition[17, 3], localOrientation[17, 4];
    input Real localCenter[17, 3], localPrincipalOrientation[17, 4];
    input Real localAnchor[16, 3], localAxis[16, 3];
    input Real bodyMass[17], subtreeMass[17], principalInertia[17, 3];
    input Real armature[21], gravity[3], damping[21], applied[21], actuator[21];
    input Integer frameAlignment[17];
    output Real bodyPosition[17, 3], bodyOrientation[17, 4], bodyRotation[17, 3, 3];
    output Real inertialPosition[17, 3], inertialOrientation[17, 4], inertialRotation[17, 3, 3];
    output Real jointAnchor[16, 3], jointAxis[16, 3], center[17, 3];
    output Real bodyInertia[17, 10], axes[21, 6], axisRate[21, 6], bodyVelocity[17, 6];
    output Real composite[17, 10], mass[156], factor[156], inverseDiagonal[21];
    output Real bias[21], damper[21], passive[21], smoothForce[21], smoothAcceleration[21];
  algorithm
    (bodyPosition, bodyOrientation, bodyRotation, jointAnchor, jointAxis) :=
      Kinematics.worldFrames(position, referencePosition, Layout.bodyParent, Layout.bodyFirstJoint,
        Layout.bodyJointCount, Layout.jointType, Layout.positionStart,
        localPosition, localOrientation, localAnchor, localAxis);
    (inertialPosition, inertialOrientation, inertialRotation) := Kinematics.inertialFrames(bodyPosition,
      bodyOrientation, bodyRotation, localCenter, localPrincipalOrientation, frameAlignment);
    center := SpatialGeometry.subtreeCenters(inertialPosition, bodyMass, subtreeMass, Layout.bodyParent);
    bodyInertia := SpatialGeometry.bodyInertias(inertialPosition, inertialRotation, principalInertia,
      bodyMass, center, Layout.bodyRoot);
    axes := SpatialGeometry.motionAxes(bodyRotation, center, Layout.bodyRoot, jointAnchor, jointAxis,
      Layout.jointBody, Layout.jointType, Layout.velocityStart, size(velocity, 1));
    (bodyVelocity, axisRate) := RigidBody.velocityKinematics(axes, velocity, Layout.bodyParent,
      Layout.bodyFirstJoint, Layout.bodyJointCount, Layout.jointType, Layout.velocityStart);
    (composite, mass) := RigidBody.packedInertia(bodyInertia, Layout.bodyParent, axes, Layout.axisBody,
      armature, Layout.packedStart, Layout.massColumn);
    bias := RigidBody.biasForce(bodyInertia, axes, velocity, axisRate, bodyVelocity,
      Layout.bodyParent, Layout.bodyFirstAxis, Layout.bodyAxisCount, Layout.axisBody, gravity);
    for coordinate in 1:size(velocity, 1) loop
      damper[coordinate] := if damping[coordinate] == 0 then 0 else -velocity[coordinate]*damping[coordinate];
    end for;
    passive := zeros(size(velocity, 1)) + damper;
    smoothForce := (passive - bias) + applied + actuator;
    (factor, inverseDiagonal, smoothAcceleration) := RigidBody.smoothAcceleration(
      mass, Layout.packedStart, Layout.massColumn, smoothForce);
  end evaluate;

  input Real position[22], velocity[21], referencePosition[22];
  input Real localPosition[17, 3], localOrientation[17, 4];
  input Real localCenter[17, 3], localPrincipalOrientation[17, 4];
  input Real localAnchor[16, 3], localAxis[16, 3];
  input Real bodyMass[17], subtreeMass[17], principalInertia[17, 3];
  input Real armature[21], gravity[3], damping[21], applied[21], actuator[21];
  input Integer frameAlignment[17];
  output Real bodyPosition[17, 3], bodyOrientation[17, 4], bodyRotation[17, 3, 3];
  output Real inertialPosition[17, 3], inertialOrientation[17, 4], inertialRotation[17, 3, 3];
  output Real jointAnchor[16, 3], jointAxis[16, 3], center[17, 3];
  output Real bodyInertia[17, 10], axes[21, 6], axisRate[21, 6], bodyVelocity[17, 6];
  output Real composite[17, 10], mass[156], factor[156], inverseDiagonal[21];
  output Real bias[21], damper[21], passive[21], smoothForce[21], smoothAcceleration[21];
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (bodyPosition, bodyOrientation, bodyRotation, inertialPosition, inertialOrientation, inertialRotation,
      jointAnchor, jointAxis, center, bodyInertia, axes, axisRate, bodyVelocity, composite, mass, factor,
      inverseDiagonal, bias, damper, passive, smoothForce, smoothAcceleration) =
      evaluate(sample(position), sample(velocity), sample(referencePosition), sample(localPosition),
        sample(localOrientation), sample(localCenter), sample(localPrincipalOrientation), sample(localAnchor),
        sample(localAxis), sample(bodyMass), sample(subtreeMass), sample(principalInertia), sample(armature),
        sample(gravity), sample(damping), sample(applied), sample(actuator), sample(frameAlignment));
  end when;
end NativeSmoothDynamics;
