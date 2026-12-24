// SPDX-License-Identifier: Apache-2.0
// Equations adapted from MuJoCo Warp 4.1.0, smooth.py and support.py.
// Copyright 2025 The Newton Developers.
model Agibot089ExternalWrenches "Applied, loop closure and contact wrenches for SONIC 089"
  import Frames = Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;
  import Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry.crossProduct;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function dot3
    input Real a[3], b[3];
    output Real product;
  algorithm
    product := fusedMultiplyAdd(a[3], b[3], fusedMultiplyAdd(a[1], b[1], a[2]*b[2]));
  end dot3;

  function shiftWrench
    input Real forceTorque[6] "Force followed by torque";
    input Real offset[3];
    input Boolean subtract;
    output Real torqueForce[6] "Moment at the new origin followed by force";
  protected
    Real correction[3];
  algorithm
    correction := crossProduct(offset, forceTorque[1:3]);
    torqueForce[1:3] := if subtract then forceTorque[4:6] - correction else forceTorque[4:6] + correction;
    torqueForce[4:6] := forceTorque[1:3];
  end shiftWrench;

  function generalizedWrench
    input Real axis[6], torqueForce[6];
    output Real force;
  algorithm
    force := dot3(axis[4:6], torqueForce[4:6]) + dot3(axis[1:3], torqueForce[1:3]);
  end generalizedWrench;

  function connectWrench
    input Real force[3], position[3], orientation[4], anchor[3], center[3];
    output Real torqueForce[6];
  protected
    Real rotation[3, 3];
    Real point[3];
  algorithm
    rotation := Frames.rotationMatrix(orientation);
    for component in 1:3 loop
      point[component] := position[component] + dot3(rotation[component, :], anchor);
    end for;
    torqueForce := shiftWrench(cat(1, force, zeros(3)), center - point, true);
  end connectWrench;

  function decodeContact
    input Real edges[4], friction[2], frame[3, 3], adhesion;
    input Boolean active;
    output Real forceTorque[6];
  protected
    Real local[3];
    Real normal;
  algorithm
    local := zeros(3);
    if active then
      normal := (0 + (edges[1] + edges[2])) + (edges[3] + edges[4]);
      local[1] := normal - adhesion;
      local[2] := (edges[1] - edges[2])*friction[1];
      local[3] := (edges[3] - edges[4])*friction[2];
    end if;
    for component in 1:3 loop
      forceTorque[component] := dot3(local, frame[:, component]);
      forceTorque[component + 3] := dot3(zeros(3), frame[:, component]);
    end for;
  end decodeContact;

  input Real forceTorque[6] = zeros(6), axis[6] = zeros(6), offset[3] = zeros(3);
  input Real position[3] = zeros(3), orientation[4] = {1, 0, 0, 0}, anchor[3] = zeros(3), center[3] = zeros(3);
  input Real edges[4] = zeros(4), friction[2] = {1, 1}, frame[3, 3] = identity(3), adhesion = 0;
  input Boolean active = false, subtract = true;
  output Real shifted[6] = shiftWrench(forceTorque, offset, subtract);
  output Real projected = generalizedWrench(axis, shifted);
  output Real equalityWrench[6] = connectWrench(forceTorque[1:3], position, orientation, anchor, center);
  output Real contact[6] = decodeContact(edges, friction, frame, adhesion, active);
end Agibot089ExternalWrenches;
