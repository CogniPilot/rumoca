// SPDX-License-Identifier: Apache-2.0
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
// Adapted from MuJoCo Warp 3.8.1 smooth.py subtree_vel, sensor.py
// _frame_quat, _accelerometer and _contact, and support.py contact_force_fn.
within;
model BacklashSensors "Sensors for the Velocity2 floating base, 14 motor links and terrain"
  import P = PollenReward;
  import G = Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry;
  import Q = Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;

  function motion "Use the body velocity already computed for the sparse dynamics"
    input Real velocity[6], center[3], root[3], subtree[3], matrix[3,3];
    input Real mass, inertia[3];
    output Real values[21];
  protected
    Real principal[3];
  algorithm
    values := zeros(21);
    values[1:6] := velocity;
    values[7:9] := velocity[4:6]-G.crossProduct(center-root,velocity[1:3]);
    values[10:12] := mass*values[7:9];
    values[16:18] := center;
    values[19:21] := subtree;
    principal := zeros(3);
    for i in 1:3 loop
      principal[i] := P.projection(matrix[:,i],velocity[1:3])*inertia[i];
    end for;
    for i in 1:3 loop
      values[12+i] := P.projection(matrix[i,:],principal);
    end for;
  end motion;

  input Real velocity[6] = zeros(6), center[3] = zeros(3), root[3] = zeros(3);
  input Real subtree[3] = zeros(3), matrix[3,3] = identity(3), mass = 1, inertia[3] = ones(3);
  input Real orientation[4] = {1,0,0,0}, localQuat[4] = {1,0,0,0};
  input Integer siteOrder = 1;
  input Real axes[6,6] = zeros(6,6), acceleration[6] = zeros(6), gravity[3] = zeros(3);
  input Real site[3] = zeros(3), links[5,21] = zeros(5,21), masses[5] = ones(5);
  input Real subtrees[5] = ones(5), left[3] = zeros(3), neck[3] = zeros(3), right[3] = zeros(3);
  input Real angLeft[2,3] = zeros(2,3), angNeck[2,3] = zeros(2,3), angRight[2,3] = zeros(2,3);
  input Real friction[2] = ones(2), force[4] = zeros(4);

  output Real link[21] = motion(velocity,center,root,subtree,matrix,mass,inertia);
  output Real quaternion[4] = Q.frameProduct(orientation,localQuat,siteOrder);
  output Real imu[9] = P.baseImu(link,axes,velocity,acceleration,gravity,site,matrix);
  output Real linear[6,3] = P.chainLinear(links,subtrees);
  output Real rootVelocity[3] = P.trunkLinear(link,left,neck,right,mass);
  output Real angular[2,3] = P.chainAngular(links,linear,masses,subtrees,root,rootVelocity);
  output Real momentum[3] = P.trunkAngular(link,rootVelocity,mass,angLeft,angNeck,angRight);
  output Real pointForce[3] = P.groundPointForce(matrix,friction,force);
end BacklashSensors;
