// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Adapted from NablaEngine g1_engine/step.py and source.py, Copyright 2026 The NablaEngine Authors.
// https://github.com/sailab-ai/NablaEngine/tree/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/g1_engine
within Rumoca.MultiBodyLie;
package HingeSteps "Independent row operations on a floating-base tree"
  import K = Rumoca.MultiBodyLie.FusedKinematics;
  import R = Rumoca.MultiBodyLie.RootFrame;
  import P = Rumoca.MultiBodyLie.PyramidBlocks;
  import crossProduct = Rumoca.LinearAlgebra.FusedProducts.vectorProduct;
  import dot3 = Rumoca.LinearAlgebra.FusedProducts.dot3;
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;

  function pdDemand "Evaluate either an error feedback drive or a gain with affine bias"
    input Real kp, kd, angle, speed, command;
    input Boolean affine "Evaluate the position bias before adding the velocity bias";
    output Real demanded;
  algorithm
    // Round the separate position bias as in NablaEngine forest_engine/step.py
    // (The NablaEngine Authors, Apache-2.0, version 1.0.5).
    demanded := if affine then fma(-kd,speed,fma(kp,command,-kp*angle))
      else fma(kp,command-angle,-kd*speed);
  end pdDemand;

  function place "Compose parent, mount and hinge rotations before rotating the axis"
    input Real parent[7] "Position and scalar-first quaternion";
    input Real joint[14] "Offset, mount quaternion, turn quaternion and axis";
    output Real state[10] "Position, orientation and world hinge axis";
  algorithm
    state[1:3] := parent[1:3]+K.rotate(parent[4:7],joint[1:3]);
    state[4:7] := K.product(K.product(parent[4:7],joint[4:7]),joint[8:11]);
    state[8:10] := K.rotate(state[4:7],joint[12:14]);
  end place;

  function descend "Transfer velocity and acceleration from a parent to one child"
    input Real upstream[9] "Angular speed, angular acceleration and linear acceleration";
    input Real origin[3], position[3], axis[3], speed;
    output Real motion[9];
  protected
    Real omega[3], alpha[3], w[3], r[3];
  algorithm
    omega := upstream[1:3];
    alpha := upstream[4:6];
    w := axis*speed;
    r := position-origin;
    motion[1:3] := omega+w;
    motion[4:6] := alpha+crossProduct(omega,w);
    motion[7:9] := upstream[7:9]+crossProduct(alpha,r)+crossProduct(omega,crossProduct(omega,r));
  end descend;

  function wrench "Newton-Euler force and moment at a body's origin"
    input Real c[3], frame[4], principal[3], massValue, motion[9];
    output Real load[6];
  protected
    Real omega[3], alpha[3], force[3];
  algorithm
    omega := motion[1:3];
    alpha := motion[4:6];
    force := massValue*(motion[7:9]+crossProduct(alpha,c)+crossProduct(omega,crossProduct(omega,c)));
    load[1:3] := force;
    load[4:6] := R.inertiaVector(frame,principal,alpha)
      +crossProduct(omega,R.inertiaVector(frame,principal,omega))+crossProduct(c,force);
  end wrench;

  function spatial "Bias wrench and ten composite-inertia coefficients for one isolated body"
    input Real pose[7], root[3], motion[9];
    input Real body[11] "Mass, center in body frame, principal moments and inertia quaternion";
    output Real state[16];
  protected
    Real c[3], frame[4], principal[3];
  algorithm
    principal := body[5:7];
    c := K.rotate(pose[4:7],body[2:4]);
    frame := K.product(pose[4:7],body[8:11]);
    state[1:6] := wrench(c,frame,principal,body[1],motion);
    state[7:16] := R.spatialInertia(frame,principal,pose[1:3]+c-root,body[1]);
  end spatial;

  function ascend "Fold one child's wrench and composite inertia into its parent"
    input Real prior[16], child[16], origin[3], position[3];
    output Real state[16];
  algorithm
    state[1:3] := prior[1:3]+child[1:3];
    state[4:6] := prior[4:6]+(child[4:6]+crossProduct(position-origin,child[1:3]));
    state[7:16] := prior[7:16]+child[7:16];
  end ascend;

  function hinge "Angular and linear parts of one hinge column at the root"
    input Real axis[3], root[3], position[3];
    output Real column[6];
  algorithm
    column := cat(1,axis,crossProduct(axis,root-position));
  end hinge;

  function momentum "Projection of a subtree's spatial inertia onto a motion column"
    input Real composite[10], column[6];
    output Real result[6];
  algorithm
    (result[1:3],result[4:6]) := R.applyInertia(composite,column[1:3],column[4:6]);
  end momentum;

  function mass "Entry between an ancestor column and a descendant's momentum"
    input Real column[6], momentumColumn[6];
    output Real result[1];
  algorithm
    result[1] := dot3(column[1:3],momentumColumn[1:3])+dot3(column[4:6],momentumColumn[4:6]);
  end mass;

  function limit "Joint limit gap and signed column"
    input Real position, bounds[2];
    output Real result[2];
  protected
    Real left, right;
  algorithm
    left := position-bounds[1];
    right := bounds[2]-position;
    result := {min(left,right),if left < right then 1.0 else -1.0};
  end limit;

  function reference "Row reference for limits and regular contact"
    input Real coefficients[3], velocity, gap;
    output Real result[2];
  algorithm
    result[1] := fma(-coefficients[1],gap,-coefficients[2]*velocity);
    result[2] := fma(-coefficients[2],velocity,-coefficients[1]*gap);
  end reference;

  function jacobian "One contact support column in the three local directions"
    input Real column[6], root[3], point[3], axes[9], signFactor;
    output Real result[3];
  protected
    Real velocity[3];
  algorithm
    velocity := signFactor*(column[4:6]+crossProduct(column[1:3],point-root));
    result[1] := dot3(axes[1:3],velocity);
    result[2] := dot3(axes[4:6],velocity);
    result[3] := dot3(axes[7:9],velocity);
  end jacobian;
  function geomPose
    input Real pose[7], localGeometry[9];
    output Real result[9];
  algorithm
    result := cat(1,pose[1:3]+K.rotate(pose[4:7],localGeometry[1:3]),
      K.rotate(K.product(pose[4:7],localGeometry[4:7]),{0,0,1}),localGeometry[8:9],
      {localGeometry[8]+localGeometry[9]});
  end geomPose;

  function candidate "Padded broad phase and exact narrow-phase entry"
    input Real a[4], b[4] "Geometry centers and bounding radii";
    input Boolean floorPair;
    output Real keep[2];
  protected
    Real d, radius;
  algorithm
    if floorPair then
      keep := {if b[3] <= fma(b[4],1+1e-5,1e-6) then 1.0 else 0.0,if b[3] <= b[4] then 1.0 else 0.0};
    else
      d := dot3(b[1:3]-a[1:3],b[1:3]-a[1:3]);
      radius := a[4]+b[4];
      keep := {if d <= fma(radius*radius,1+1e-5,1e-12) then 1.0 else 0.0,if d <= radius^2 then 1.0 else 0.0};
    end if;
  end candidate;

  function manifold
    import M = Rumoca.MultiBodyLie.CapsuleManifold;
    input Real a[8], b[8];
    input Boolean floorPair;
    input Boolean regularize = false;
    output Real result[28] "Two positions, three basis vectors, gap and one-based endpoint per frame";
  protected
    Integer count, slot[2];
    Real position[2,3], frame[2,3,3], gap[2];
  algorithm
    if floorPair then
      (count,position,frame,gap,slot) := M.floorPoints(b[1:3],b[4:6],b[7],b[8]);
    else
      (count,position,frame,gap,slot) := M.pairPoints(a[1:3],a[4:6],a[7],a[8],b[1:3],b[4:6],b[7],b[8],regularize);
    end if;
    result := cat(1,position[1,:],frame[1,1,:],frame[1,2,:],frame[1,3,:],
      {gap[1],if count>0 then 1.0+slot[1] else 0.0},
      position[2,:],frame[2,1,:],frame[2,2,:],frame[2,3,:],
      {gap[2],if count>1 then 1.0+slot[2] else 0.0});
  end manifold;

  function inverseWeight
    input Real weights[2], friction;
    input Boolean pyramid;
    output Real result[1];
  protected
    Real w;
  algorithm
    w := weights[1]+weights[2];
    result[1] := if pyramid then fma(friction*friction,w,w)*2*friction*friction else w;
  end inverseWeight;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.MultiBodyLie.HingeSteps.place\">place</a> to compose a
parent pose with a joint mount and hinge rotation. The result includes the hinge axis
in world coordinates. Supply scalar-first quaternions.</p>
<p>The drive calculation
<a href=\"modelica://Rumoca.MultiBodyLie.HingeSteps.pdDemand\">pdDemand</a> evaluates a
proportional position error minus a speed term. Its affine option changes the order of
operations, which can affect rounding even with identical gains.</p>
</html>"));
end HingeSteps;
