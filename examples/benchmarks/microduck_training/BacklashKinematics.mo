// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Modelica adaptation of MuJoCo Warp 3.8.1, smooth.py (_kinematics,
// _subtree_com_init, _subtree_com_acc, _subtree_div, _cinert, _cdof,
// _comvel_branch, _crb_accumulate and _qM_sparse) and math.py.
// Copyright 2025 The Newton Developers.
// The joint and branch contract comes from Pollen Robotics' robot_walk_backlash.xml,
// microduck_rl revision 2f1f76bc6abb4df32ebf46510215b3d2c497c2b9.
within;
model BacklashKinematics "Frame and spatial operators for a free base with paired hinges"
  import Rumoca.MathUtilities.fusedMultiplyAdd;
  import Frames = Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;
  import Geometry = Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry;
  import Rigid = Rumoca.Benchmarks.MuJoCo.Warp.RigidBody;

  function pairedFrame "Apply the encoder hinge and gear play in XML order"
    input Real parent[7], mount[3], orientation[4];
    input Real anchor[2,3], axis[2,3], coordinates[2], reference[2];
    output Real frame[19] "Body pose followed by the two world anchor/axis pairs";
  protected
    Real pose[7], attachment[6];
  algorithm
    pose := Frames.mountPose(parent[1:3],parent[4:7],mount,orientation);
    for i in 1:2 loop
      // The second axis is expressed in the pose left by the first joint.
      // Normalization is a body operation, performed after both hinges.
      attachment := Frames.jointFrame(pose,anchor[i,:],axis[i,:]);
      frame[6*i+2:6*i+7] := attachment;
      pose := Frames.displaceJoint(pose,attachment,anchor[i,:],axis[i,:],
        {coordinates[i],0.0,0.0,0.0},reference[i],3);
    end for;
    frame[1:3] := pose[1:3];
    frame[4:7] := Frames.normalizeQuaternion(pose[4:7],roundScalarSquare = true);
  end pairedFrame;

  function matrix "3.8.1 _compute_body_matrices and _*_local_to_global"
    input Real q[4];
    input Integer body;
    output Real result[3,3];
  algorithm
    result := Frames.rotationMatrix(q);
    if body == 1 then
      // The body-only kernel rounds x*z first in the two xz entries.
      result[1,3] := 2*fusedMultiplyAdd(q[1], q[3], q[2]*q[4]);
      result[3,1] := 2*fusedMultiplyAdd(-q[1], q[3], q[2]*q[4]);
    end if;
  end matrix;

  function inertialFrame "_cinert contracts each matrix product in x, y, z order"
    input Real position[3], rotation[3,3], mass, principal[3], center[3];
    output Real result[10];
  protected
    Real offset[3], a[3], b[3], x, y, z;
    Integer rows[6], cols[6];
  algorithm
    rows := {1,2,3,1,1,2};
    cols := {1,2,3,2,3,3};
    for i in 1:6 loop
      a := rotation[rows[i],:] .* principal;
      b := rotation[cols[i],:];
      result[i] := fusedMultiplyAdd(a[3],b[3],fusedMultiplyAdd(a[2],b[2],a[1]*b[1]));
    end for;
    offset := position-center;
    x := offset[1];
    y := offset[2];
    z := offset[3];
    result[1] := fusedMultiplyAdd(mass,y*y+z*z,result[1]);
    result[2] := fusedMultiplyAdd(mass,fusedMultiplyAdd(x,x,z*z),result[2]);
    result[3] := fusedMultiplyAdd(mass,fusedMultiplyAdd(x,x,y*y),result[3]);
    result[4] := fusedMultiplyAdd(-mass*x,y,result[4]);
    result[5] := fusedMultiplyAdd(-mass*x,z,result[5]);
    result[6] := fusedMultiplyAdd(-mass*y,z,result[6]);
    result[7:9] := mass*offset;
    result[10] := mass;
  end inertialFrame;

  function firstMoment
    input Real position[3], mass;
    output Real moment[3];
  algorithm
    moment := position*mass;
  end firstMoment;

  function centerOfMass
    input Real mass, moment[3];
    output Real center[3];
  algorithm
    center := if mass == 0 then moment else moment/mass;
  end centerOfMass;

  function freeAxes
    input Real rotation[3,3], center[3], anchor[3];
    output Real axes[6,6];
  algorithm
    axes := zeros(6,6);
    for i in 1:3 loop
      axes[i,i+3] := 1;
      axes[i+3,:] := Geometry.angularAxis(rotation[:,i],center-anchor);
    end for;
  end freeAxes;

  function hingeAxis
    input Real axis[3], center[3], anchor[3];
    output Real motion[6];
  algorithm
    motion := Geometry.angularAxis(axis,center-anchor);
  end hingeAxis;

  function freeMotion
    input Real axes[6,6], rates[6];
    output Real state[7,6] "Body velocity followed by the six axis derivatives";
  protected
    Real velocity[6];
  algorithm
    velocity := zeros(6);
    for i in 1:3 loop
      velocity := Rigid.addVelocity(velocity,axes[i,:],rates[i]);
      state[i+1,:] := zeros(6);
    end for;
    // All three rotational axes have the same pre-rotation velocity.
    for i in 4:6 loop
      state[i+1,:] := Rigid.motionCross(velocity,axes[i,:]);
    end for;
    for i in 4:6 loop
      velocity := Rigid.addVelocity(velocity,axes[i,:],rates[i]);
    end for;
    state[1,:] := velocity;
  end freeMotion;

  function pairedMotion
    input Real parent[6], axes[2,6], rates[2];
    output Real state[3,6] "Body velocity followed by the two axis derivatives";
  protected
    Real velocity[6];
  algorithm
    velocity := parent;
    for i in 1:2 loop
      state[i+1,:] := Rigid.motionCross(velocity,axes[i,:]);
      velocity := Rigid.addVelocity(velocity,axes[i,:],rates[i]);
    end for;
    state[1,:] := velocity;
  end pairedMotion;

  function axisMomentum
    input Real composite[10], axis[6];
    output Real momentum[6];
  algorithm
    momentum := Rigid.inertiaProduct(composite,axis,false);
  end axisMomentum;

  function accumulate
    input Real prior, value;
    output Real total;
  algorithm
    total := prior+value;
  end accumulate;

  input Real parent[7] = {0,0,0,1,0,0,0}, mount[3] = zeros(3), orientation[4] = {1,0,0,0};
  input Real anchor[2,3] = zeros(2,3), axis[2,3] = {{0,0,1},{0,0,1}};
  input Real coordinates[7] = {0,0,0,1,0,0,0}, reference[2] = zeros(2);
  input Integer kind = 0, siteOrder = 1;
  input Real localPosition[3] = zeros(3), localRotation[4] = {1,0,0,0};
  input Real mass = 1, subtreeMass = 1, inertia[3] = ones(3), offset[3] = zeros(3);
  input Real rates[6] = zeros(6), axes[2,6] = zeros(2,6), other[6] = zeros(6);
  input Real composite[10] = zeros(10), armature = 0;
  output Real base[13] = Frames.bodyFrame(parent[1:3],parent[4:7],mount,orientation,
    anchor[1,:],axis[1,:],coordinates,reference[1],kind);
  output Real link[19] = pairedFrame(parent,mount,orientation,anchor,axis,coordinates[1:2],reference);
  output Real position[3] = Frames.transformPoint(parent[1:3],parent[4:7],localPosition);
  output Real quaternion[4] = Frames.frameProduct(parent[4:7],localRotation,siteOrder);
  output Real rotation[3,3] = matrix(quaternion,siteOrder);
  output Real moment[3] = firstMoment(position,mass);
  output Real center[3] = centerOfMass(subtreeMass,offset);
  output Real shifted[10] = inertialFrame(position,rotation,mass,inertia,center);
  output Real free[6,6] = freeAxes(rotation,center,localPosition);
  output Real hinge[6] = hingeAxis(axis[1,:],center,localPosition);
  output Real velocity[7,6] = freeMotion(free,rates);
  output Real jointVelocity[3,6] = pairedMotion(velocity[1,:],axes,rates[1:2]);
  output Real momentum[6] = axisMomentum(composite,hinge);
  output Real product = Rigid.spatialDot(other,momentum);
  output Real entry = accumulate(armature,product);
end BacklashKinematics;
