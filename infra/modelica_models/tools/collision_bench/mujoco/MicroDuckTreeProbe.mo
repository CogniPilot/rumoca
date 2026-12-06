// SPDX-License-Identifier: Apache-2.0
model MicroDuckTreeProbe "Assemble unconstrained dynamics in the MuJoCo velocity basis"
  import Tree = Rumoca.MultiBodyLie.Math;
  import Quat = Rumoca.LieGroups.SO3.Quat;
  constant Integer bodies = 15;
  constant Integer hinges = 14;
  constant Integer dofs = 20;
  constant Integer parent[bodies] = {0,1,2,3,4,5,1,7,8,9,1,11,12,13,14};
  input Real mountPosition[hinges,3] = zeros(hinges,3);
  input Real mountOrientation[hinges,4] = {{1,0,0,0} for i in 1:hinges};
  input Real axis[hinges,3] = {{0,0,1} for i in 1:hinges};
  input Real referencePosition[hinges] = zeros(hinges);
  input Real armature[hinges] = ones(hinges);
  input Real mass[bodies] = ones(bodies);
  input Real centerOfMass[bodies,3] = zeros(bodies,3);
  input Real principalAxes[bodies,4] = {{1,0,0,0} for i in 1:bodies};
  input Real principalInertia[bodies,3] = ones(bodies,3);
  input Real gravity[3] = {0,0,-9.81};
  input Real trunkPosition[3] = zeros(3);
  input Real trunkOrientation[4] = {1,0,0,0};
  input Real jointPosition[hinges] = zeros(hinges);
  input Real velocity[dofs] = zeros(dofs);
  output Real massMatrix[dofs,dofs];
  output Real bias[dofs];
  output Real bodyPosition[bodies,3];
  output Real bodyRotation[bodies,3,3];
  output Real jointAxis[hinges,3];
protected
  Real mount[hinges,3,3];
  Real inertiaRotation[bodies,3,3];
  Real spatialInertia[bodies,6,6];
  Real worldToTrunk[3,3];
  Real basisChange[dofs,dofs];
  Real localVelocity[dofs];
  Real basisDerivative[dofs];
  Real localMass[dofs,dofs];
  Real localBias[dofs];
  Real unusedAcceleration[dofs];
equation
  for i in 1:hinges loop
    mount[i,:,:] = Quat.to_DCM(mountOrientation[i,:]);
    bodyPosition[i + 1,:] = bodyPosition[parent[i + 1],:] + bodyRotation[parent[i + 1],:,:] * mountPosition[i,:];
    bodyRotation[i + 1,:,:] = bodyRotation[parent[i + 1],:,:] * mount[i,:,:] *
      Tree.axisRotation(axis[i,:], jointPosition[i] - referencePosition[i]);
    jointAxis[i,:] = bodyRotation[i + 1,:,:] * axis[i,:];
  end for;
  for i in 1:bodies loop
    inertiaRotation[i,:,:] = Quat.to_DCM(principalAxes[i,:]);
    spatialInertia[i,:,:] = Tree.spatialInertia(mass[i], centerOfMass[i,:],
      inertiaRotation[i,:,:] * diagonal(principalInertia[i,:]) * transpose(inertiaRotation[i,:,:]));
  end for;
  bodyPosition[1,:] = trunkPosition;
  bodyRotation[1,:,:] = Quat.to_DCM(trunkOrientation);
  worldToTrunk = transpose(bodyRotation[1,:,:]);
  // MuJoCo orders world linear and body angular velocities first. The
  // floating-tree kernel orders body angular and body linear velocities first.
  basisChange[1:6,1:6] = [zeros(3,3), identity(3); worldToTrunk, zeros(3,3)];
  basisChange[1:6,7:dofs] = zeros(6,hinges);
  basisChange[7:dofs,1:6] = zeros(hinges,6);
  basisChange[7:dofs,7:dofs] = identity(hinges);
  localVelocity = basisChange * velocity;
  // The derivative of the rotating linear-velocity basis contributes to bias.
  basisDerivative = cat(1, zeros(3), -cross(localVelocity[1:3], localVelocity[4:6]), zeros(hinges));
  (localMass, localBias, unusedAcceleration) = Tree.floatingTreeDynamics(parent, mountPosition,
    mount, axis, jointPosition - referencePosition, localVelocity, spatialInertia,
    armature, worldToTrunk * gravity, zeros(dofs));
  massMatrix = transpose(basisChange) * localMass * basisChange;
  bias = transpose(basisChange) * (localBias + localMass * basisDerivative);
end MicroDuckTreeProbe;
