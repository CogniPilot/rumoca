// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.MultiBodyLie;
package HingeObservations "Kinematics of a floating-base tree for a body-motion loss"
  import K = Rumoca.MultiBodyLie.FusedKinematics;
  import dot3 = Rumoca.LinearAlgebra.FusedProducts.dot3;
  import R = Rumoca.MultiBodyLie.RootFrame;
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;
  import rotationTorque = Rumoca.MultiBodyLie.HingeLoads.rotationTorque;
  import dot4 = Rumoca.LinearAlgebra.FusedProducts.dot4;
  import S = Rumoca.MultiBodyLie.HingeSensitivity;
  import H = Rumoca.MultiBodyLie.HingeSteps;
  import crossProduct = Rumoca.LinearAlgebra.FusedProducts.vectorProduct;

  function root "Normalize the scalar-first root and express both velocities in world axes"
    input Real pose[7], rate[6];
    output Real state[13] "Position, quaternion, angular velocity, velocity at the body origin";
  protected
    Real rotation[4];
  algorithm
    rotation := pose[4:7] / S.quaternionLength(pose[4:7]);
    state := cat(1,pose[1:3],rotation,S.freeTwist(rate,rotation));
  end root;

  function child "Transfer the parent twist to a hinge at the child origin"
    input Real parent[13], joint[14], speed;
    output Real state[13];
  protected
    Real placed[10], omega[3], velocity[3];
  algorithm
    placed := H.place(parent[1:7],joint);
    omega := parent[8:10]+placed[8:10]*speed;
    velocity := parent[11:13]+crossProduct(parent[8:10],placed[1:3]-parent[1:3]);
    state := cat(1,placed[1:7],omega,velocity);
  end child;

  function moment "Add the first three entries over descendants before dividing by total mass"
    input Real pose[7], body[4] "Mass and local center of mass";
    output Real weighted[4] "First moment in world axes and mass";
  algorithm
    weighted[1:3] := (pose[1:3]+K.rotate(pose[4:7],body[2:4]))*body[1];
    weighted[4] := body[1];
  end moment;

  function center "Center of mass of a positive-mass subtree"
    input Real weighted[4];
    output Real position[3];
  algorithm
    position := weighted[1:3]/weighted[4];
  end center;

  function twist "World twist at the whole tree's center of mass"
    input Real state[13], reference[3];
    output Real velocity[6];
  algorithm
    velocity := cat(1,state[8:10],state[11:13]+crossProduct(state[8:10],reference-state[1:3]));
  end twist;

  // Tangent-space form of the observation sweep in NablaEngine
  // forest_engine/kinematics.py, Copyright 2026 The NablaEngine Authors (Apache-2.0).
  // https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/forest_engine/kinematics.py
  function twistLoad "Move a velocity covector from a common reference to the body origin"
    input Real state[13], reference[3], seed[6];
    output Real load[9] "Reference gradient, angular and linear velocity gradient";
  algorithm
    load[1:3] := crossProduct(seed[4:6],state[8:10]);
    load[4:6] := seed[1:3]+crossProduct(reference-state[1:3],seed[4:6]);
    load[7:9] := seed[4:6];
  end twistLoad;

  function bodyLoad "Project the orientation covector before adding the first moment"
    input Real q[4], body[4], gradient[3], reference[3], positionSeed[3], rotationSeed[4];
    output Real load[6] "Force and world torque at the body origin";
  protected
    Real arm[3], force[3], torque[3];
  algorithm
    arm := K.rotate(q,body[2:4]);
    force := body[1]*gradient;
    torque := rotationTorque(q,rotationSeed);
    load := cat(1,positionSeed-reference+force,torque+crossProduct(arm,force));
  end bodyLoad;

  function hingeLoad "Resolve motion along a hinge, passing the remaining virtual work to its parent"
    input Real load[12], arm[3], axis[3], speed, parentOmega[3];
    output Real result[14] "Parent load followed by the angle and rate gradients";
  protected
    Real motion[3], force[3], torque[3];
  algorithm
    motion := crossProduct(load[10:12],parentOmega);
    force := load[1:3]+motion;
    torque := load[4:6]+crossProduct(axis,speed*load[7:9]);
    result[1:3] := force-motion;
    result[4:6] := torque+crossProduct(arm,force);
    result[7:9] := load[7:9]+crossProduct(arm,load[10:12]);
    result[10:12] := load[10:12];
    result[13] := dot3(axis,torque);
    result[14] := dot3(axis,load[7:9]);
  end hingeLoad;

  function rootLoad "The direct quaternion seeds enter before projection onto the unit sphere"
    input Real load[12], q[4], raw[4], omega[3], rotationSeed[4], normalizedSeed[4];
    output Real result[13] "Pose and generalized velocity gradients";
  protected
    Real torque[3], bar[4], radial, length;
  algorithm
    torque := load[4:6]+crossProduct(omega,load[7:9]);
    bar := 2*K.product(cat(1,{0.0},torque),q)+rotationSeed+normalizedSeed;
    radial := dot4(q,bar);
    length := S.quaternionLength(raw);
    result[1:3] := load[1:3];
    for i in 1:4 loop
      result[3+i] := fma(-q[i],radial,bar[i])/length;
    end for;
    result[8:10] := load[10:12];
    result[11:13] := R.inverseRotate(q,load[7:9]);
  end rootLoad;

  annotation(Documentation(info="<html><p>Body convention used by
<a href=\"https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/forest_engine/kinematics.py\">NablaEngine</a>.
Subtree centers use all descendant masses. Every twist uses the same
whole-tree reference point. The reduction and the edge operations are
separate so that the same equations can be differentiated at each edge.</p></html>"));
end HingeObservations;
