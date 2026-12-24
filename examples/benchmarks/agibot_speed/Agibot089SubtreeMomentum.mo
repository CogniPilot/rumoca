// SPDX-License-Identifier: Apache-2.0
// Equations adapted from MuJoCo Warp 4.1.0, smooth.py and math.py.
// Copyright 2025 The Newton Developers.
model Agibot089SubtreeMomentum "Centroidal motion for SONIC 089's subtree angular momentum sensor"
  import Frames = Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;
  import Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry.crossProduct;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function multiplyRotation
    input Real rotation[3, 3], vector[3];
    output Real product[3];
  algorithm
    // Warp on sm86 rounds the second product first in both matrix-vector products.
    for axis in 1:3 loop
      product[axis] := fusedMultiplyAdd(rotation[axis, 3], vector[3],
        fusedMultiplyAdd(rotation[axis, 1], vector[1], rotation[axis, 2]*vector[2]));
    end for;
  end multiplyRotation;

  function bodyMomentum
    input Real velocity[6], position[3], origin[3], orientation[4], inertia[3], mass;
    output Real momentum[6];
  protected
    Real rotation[3, 3];
    Real localAngular[3];
    Real linearVelocity[3];
  algorithm
    rotation := Frames.rotationMatrix(orientation);
    localAngular := multiplyRotation(transpose(rotation), velocity[1:3]);
    linearVelocity := velocity[4:6] - crossProduct(position - origin, velocity[1:3]);
    momentum[1:3] := multiplyRotation(rotation, inertia .* localAngular);
    momentum[4:6] := mass*linearVelocity;
  end bodyMomentum;

  function sumBodyMomentum
    input Real prior[6], momentum[6], offset[3];
    output Real accumulated[6];
  algorithm
    accumulated[1:3] := prior[1:3] + (momentum[1:3] + crossProduct(offset, momentum[4:6]));
    accumulated[4:6] := prior[4:6] + momentum[4:6];
  end sumBodyMomentum;

  function centerVelocity
    input Real momentum[3], mass;
    output Real velocity[3];
  algorithm
    velocity := momentum / max(1e-15, mass);
  end centerVelocity;

  function sumRootLinear
    input Real prior[3], velocity[3], mass;
    output Real momentum[3];
  algorithm
    for axis in 1:3 loop
      momentum[axis] := fusedMultiplyAdd(velocity[axis], max(1e-15, mass), prior[axis]);
    end for;
  end sumRootLinear;

  function sumRootAngular
    input Real prior[3], momentum[3], offset[3], velocity[3], worldVelocity[3], mass;
    output Real accumulated[3];
  algorithm
    accumulated := prior + (momentum + crossProduct(offset, mass*(velocity - worldVelocity)));
  end sumRootAngular;

  input Real velocity[6] = zeros(6), prior[6] = zeros(6);
  input Real position[3] = zeros(3), origin[3] = zeros(3), orientation[4] = {1, 0, 0, 0};
  input Real inertia[3] = zeros(3), mass = 1, worldVelocity[3] = zeros(3);
  output Real body[6] = bodyMomentum(velocity, position, origin, orientation, inertia, mass);
  output Real branch[6] = sumBodyMomentum(prior, body, position - origin);
  output Real center[3] = centerVelocity(branch[4:6], mass);
  output Real worldLinear[3] = sumRootLinear(prior[4:6], center, mass);
  output Real worldAngular[3] = sumRootAngular(prior[1:3], branch[1:3], position - origin, center, worldVelocity, mass);
end Agibot089SubtreeMomentum;
