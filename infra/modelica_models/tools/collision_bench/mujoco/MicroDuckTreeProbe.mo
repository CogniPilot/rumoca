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

  function bodyGeometry "Convert fixed body and joint frames into the coordinates used by the dynamics"
    input Real mountOrientation[hinges,4];
    input Real mass[bodies];
    input Real centerOfMass[bodies,3];
    input Real principalAxes[bodies,4];
    input Real principalInertia[bodies,3];
    output Real mount[hinges,3,3];
    output Real spatialInertia[bodies,6,6];
  protected
    Real rotation[3,3];
  algorithm
    for i in 1:hinges loop
      mount[i,:,:] := Quat.to_DCM(mountOrientation[i,:]);
    end for;
    for i in 1:bodies loop
      rotation := Quat.to_DCM(principalAxes[i,:]);
      spatialInertia[i,:,:] := Tree.spatialInertia(mass[i], centerOfMass[i,:],
        rotation * diagonal(principalInertia[i,:]) * transpose(rotation));
    end for;
  end bodyGeometry;

  function treeDynamics
    input Real mountPosition[hinges,3];
    input Real mount[hinges,3,3];
    input Real axis[hinges,3];
    input Real referencePosition[hinges];
    input Real armature[hinges];
    input Real spatialInertia[bodies,6,6];
    input Real gravity[3];
    input Real trunkPosition[3];
    input Real trunkOrientation[4];
    input Real jointPosition[hinges];
    input Real velocity[dofs];
    output Real massMatrix[dofs,dofs];
    output Real bias[dofs];
    output Real bodyPosition[bodies,3];
    output Real bodyRotation[bodies,3,3];
    output Real jointAxis[hinges,3];
  protected
    Real worldToTrunk[3,3];
    Real localVelocity[dofs];
    Real linearBasisDerivative[3];
    Real localMass[dofs,dofs];
    Real localBias[dofs];
    Real massRight[dofs,dofs];
    Real correctedBias[dofs];
  algorithm
    bodyPosition := zeros(bodies, 3);
    bodyRotation := zeros(bodies, 3, 3);
    bodyPosition[1,:] := trunkPosition;
    bodyRotation[1,:,:] := Quat.to_DCM(trunkOrientation);
    for i in 1:hinges loop
      bodyPosition[i + 1,:] := bodyPosition[parent[i + 1],:] + bodyRotation[parent[i + 1],:,:] * mountPosition[i,:];
      bodyRotation[i + 1,:,:] := bodyRotation[parent[i + 1],:,:] * mount[i,:,:] *
        Tree.axisRotation(axis[i,:], jointPosition[i] - referencePosition[i]);
      jointAxis[i,:] := bodyRotation[i + 1,:,:] * axis[i,:];
    end for;
    worldToTrunk := transpose(bodyRotation[1,:,:]);
    // MuJoCo orders world linear and body angular velocities first. The
    // floating-tree kernel orders body angular and body linear velocities first.
    localVelocity := cat(1, velocity[4:6], worldToTrunk * velocity[1:3], velocity[7:dofs]);
    // The derivative of the rotating linear-velocity basis contributes to bias.
    linearBasisDerivative := -cross(localVelocity[1:3], localVelocity[4:6]);
    (localMass, localBias) := Tree.floatingTreeMassBias(parent, mountPosition,
      mount, axis, jointPosition - referencePosition, localVelocity, spatialInertia,
      armature, worldToTrunk * gravity);
    // Only the three linear coordinates rotate. The other coordinates move
    // directly to their new positions in the basis.
    massRight[:,1:3] := localMass[:,4:6] * worldToTrunk;
    massRight[:,4:6] := localMass[:,1:3];
    massRight[:,7:dofs] := localMass[:,7:dofs];
    massMatrix[1:3,:] := transpose(worldToTrunk) * massRight[4:6,:];
    massMatrix[4:6,:] := massRight[1:3,:];
    massMatrix[7:dofs,:] := massRight[7:dofs,:];
    correctedBias := localBias + localMass[:,4:6] * linearBasisDerivative;
    bias := cat(1, transpose(worldToTrunk) * correctedBias[4:6], correctedBias[1:3], correctedBias[7:dofs]);
  end treeDynamics;
protected
  Real mount[hinges,3,3];
  Real spatialInertia[bodies,6,6];
equation
  (mount, spatialInertia) = bodyGeometry(mountOrientation, mass, centerOfMass, principalAxes, principalInertia);
  (massMatrix, bias, bodyPosition, bodyRotation, jointAxis) = treeDynamics(
    mountPosition, mount, axis, referencePosition, armature, spatialInertia, gravity,
    trunkPosition, trunkOrientation, jointPosition, velocity);
end MicroDuckTreeProbe;
