// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Adapted from NablaEngine forest_engine/{kinematics,adjoint}.py, Copyright 2026 The NablaEngine Authors.
// https://github.com/sailab-ai/NablaEngine/tree/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/forest_engine
within Rumoca.MultiBodyLie;
package HingeLoads "Tangent-space reverse transport of HingeSensitivity motion fields"
  import H = Rumoca.MultiBodyLie.HingeSteps;
  import K = Rumoca.MultiBodyLie.FusedKinematics;
  import dot3 = Rumoca.LinearAlgebra.FusedProducts.dot3;
  import R = Rumoca.MultiBodyLie.RootFrame;
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;
  import crossProduct = Rumoca.LinearAlgebra.FusedProducts.vectorProduct;

  function rotationTorque "Project a quaternion cotangent to a world torque"
    input Real q[4], rotationSeed[4];
    output Real torque[3];
  algorithm
    // Vector part of rotationSeed times the conjugate of q, in the reference rounding order.
    torque[1] := fma(rotationSeed[4],q[3],fma(-rotationSeed[3],q[4],
      fma(rotationSeed[2],q[1],-rotationSeed[1]*q[2])));
    torque[2] := fma(-rotationSeed[4],q[2],fma(rotationSeed[3],q[1],
      fma(rotationSeed[2],q[4],-rotationSeed[1]*q[3])));
    torque[3] := fma(rotationSeed[4],q[1],fma(rotationSeed[3],q[2],
      fma(-rotationSeed[1],q[4],-rotationSeed[2]*q[3])));
    torque := 0.5*torque;
  end rotationTorque;

  function bodyWork "Tangent-space form of the unit-seed pullback of HingeSensitivity.work"
    input Real state[34], body[11];
    output Real load[34] "World force and torque, one padding slot, then the motion gradients";
  protected
    Real c[3], frame[4], d[3], w[3], alpha[3], delta[3], first[6], second[6];
    Real wl[3], wy[3], iw[3], il[3], iy[3], ix[3], x[3], g[3], gy[3], gw[3], cb[3], tau[3];
  algorithm
    c := K.rotate(state[4:7],body[2:4]);
    frame := K.product(state[4:7],body[8:11]);
    d := body[5:7];
    w := state[8:10];
    alpha := state[11:13];
    delta := state[29:31];
    wl := state[17:19];
    wy := state[23:25];
    first := H.wrench(c,frame,d,body[1],state[8:16]);
    second := H.wrench(c,frame,d,body[1],cat(1,zeros(3),state[29:34]));
    iw := R.inertiaVector(frame,d,w);
    il := R.inertiaVector(frame,d,wl);
    iy := R.inertiaVector(frame,d,wy);
    x := crossProduct(wl,w);
    ix := R.inertiaVector(frame,d,x);
    g := body[1]*(state[20:22]+crossProduct(wl,c));
    gy := body[1]*(state[26:28]+crossProduct(wy,c));
    gw := crossProduct(g,w);
    cb := crossProduct(first[1:3],wl)+crossProduct(g,alpha)+crossProduct(gw,w);
    cb := cb-(crossProduct(second[1:3],wy)+crossProduct(gy,delta));
    tau := crossProduct(R.inertiaVector(frame,d,alpha),wl)-crossProduct(alpha,il);
    tau := tau+(crossProduct(iw,x)-crossProduct(w,ix));
    tau := tau-(crossProduct(R.inertiaVector(frame,d,delta),wy)-crossProduct(delta,iy));
    load[1:3] := zeros(3);
    load[4:6] := -(tau+crossProduct(c,cb));
    load[7] := 0;
    load[8:10] := -(crossProduct(crossProduct(w,c),g)+crossProduct(c,gw)+crossProduct(iw,wl)+ix);
    load[11:13] := -(crossProduct(c,g)+il);
    load[14:16] := -g;
    load[17:19] := -first[4:6];
    load[20:22] := -first[1:3];
    load[23:25] := second[4:6];
    load[26:28] := second[1:3];
    load[29:31] := crossProduct(c,gy)+iy;
    load[32:34] := gy;
    annotation(Documentation(info="<html><p>Use the symmetry of world inertia when
transposing its action. The two lever arms are differentiated at the body origin.
The scalar comparison function is HingeSensitivity.work. Its unit quaternion
gradient projects to the world torque in slots 4 through 6.</p></html>"));
  end bodyWork;

  function geometryLoad "Move a shape's force and moment to its body origin"
    input Real center[3], geometry[3], seed[6];
    output Real load[6] "World force and moment";
  algorithm
    load[1:3] := seed[1:3];
    load[4:6] := seed[4:6]+crossProduct(geometry-center,seed[1:3]);
  end geometryLoad;

  function rootMoment "Resolve the torque from the root motion channels in local coordinates"
    input Real state[34], load[34];
    output Real localTorque[3];
  protected
    Real torque[3];
  algorithm
    torque := load[4:6]+crossProduct(state[8:10],load[8:10]);
    torque := torque+crossProduct(state[11:13],load[11:13]);
    torque := torque+crossProduct(state[29:31],load[29:31]);
    torque := torque+crossProduct(state[17:19],load[17:19]);
    torque := torque+crossProduct(state[23:25],load[23:25]);
    localTorque := R.inverseRotate(state[4:7],torque);
  end rootMoment;

  function rootWork "Resolve a root's motion gradients in its free-joint coordinates"
    input Real state[34], raw[4], load[34];
    output Real gradient[13] "Position, orientation, linear and angular velocity";
  algorithm
    gradient := cat(1,load[1:3],2*K.product(raw,cat(1,{0.0},rootMoment(state,load))),
      zeros(3),R.inverseRotate(state[4:7],load[8:10]));
  end rootWork;

  function jointWork "Propagate the force, torque and motion covectors to a parent hinge"
    input Real parent[34], position[3], axis[3], components[5], load[34];
    input Boolean orderedAxis;
    output Real result[42] "Parent load, angle and rate, then both centrifugal terms";
  protected
    Real w[3], arm[3], armBar[3], axisBar[3], centripetal[3], spin[3], force[3], torque[3];
  algorithm
    w := parent[8:10];
    arm := position-parent[1:3];
    spin := load[8:10]+crossProduct(load[11:13],w);
    for k in 1:3 loop
      axisBar[k] := fma(components[4],load[22+k],fma(components[2],load[16+k],
        fma(components[5],load[28+k],fma(components[3],spin[k],components[1]*load[10+k]))));
    end for;
    centripetal := crossProduct(load[14:16],w);
    armBar := crossProduct(load[14:16],parent[11:13])+crossProduct(centripetal,w);
    armBar := armBar+crossProduct(load[32:34],parent[29:31]);
    armBar := armBar+crossProduct(load[20:22],parent[17:19]);
    armBar := armBar+crossProduct(load[26:28],parent[23:25]);
    torque := load[4:6]+crossProduct(axis,axisBar);
    force := load[1:3]+armBar;
    result[1:3] := force-armBar;
    result[4:6] := torque+crossProduct(arm,force);
    result[7] := 0;
    result[8:10] := load[8:10]+crossProduct(axis*components[3],load[11:13]);
    // These terms enter the parent's running total after the spin covector.
    result[37:39] := crossProduct(crossProduct(w,arm),load[14:16]);
    result[40:42] := crossProduct(arm,centripetal);
    for j in 0:3 loop
      result[11+j*6:13+j*6] := load[11+j*6:13+j*6]+crossProduct(arm,load[14+j*6:16+j*6]);
      result[14+j*6:16+j*6] := load[14+j*6:16+j*6];
    end for;
    result[35] := if orderedAxis then fma(axis[3],torque[3],fma(axis[2],torque[2],axis[1]*torque[1]))
      else dot3(axis,torque);
    result[36] := dot3(axis,load[8:10])+dot3(load[11:13],crossProduct(w,axis));
  end jointWork;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.MultiBodyLie.HingeLoads.bodyWork\">bodyWork</a> to
recover the derivative of
<a href=\"modelica://Rumoca.MultiBodyLie.HingeSensitivity.work\">work</a> for unit
weight on its output. The 34 entries start with a world force and torque, followed by
one padding slot and the motion derivatives. Skip the padding when forming the
six-component wrench.</p>
</html>"));
end HingeLoads;
