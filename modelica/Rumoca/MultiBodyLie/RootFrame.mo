// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Adapted from NablaEngine g1_engine/source.py, Copyright 2026 The NablaEngine Authors.
// https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/g1_engine/source.py
// Composite inertia reduction adapted from g1_engine/step.py in the same revision.
within Rumoca.MultiBodyLie;
package RootFrame "World-frame RNEA at body origins and composite inertias about the floating base"
  import vectorProduct = Rumoca.LinearAlgebra.FusedProducts.vectorProduct;
  import dot3 = Rumoca.LinearAlgebra.FusedProducts.dot3;
  import Kinematics = Rumoca.MultiBodyLie.FusedKinematics;
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;

  function inverseRotate
    input Real q[4], vectorInWorld[3];
    output Real vectorInBody[3];
  protected
    Real t[3];
  algorithm
    // Crossing in this order preserves which product is rounded for inverse rotation.
    t := 2*vectorProduct(vectorInWorld,q[2:4]);
    vectorInBody[1] := fma(q[4],t[2],fma(-q[3],t[3],fma(q[1],t[1],vectorInWorld[1])));
    vectorInBody[2] := fma(q[2],t[3],fma(-q[4],t[1],fma(q[1],t[2],vectorInWorld[2])));
    vectorInBody[3] := fma(q[3],t[1],fma(-q[2],t[2],fma(q[1],t[3],vectorInWorld[3])));
  end inverseRotate;

  function inertiaVector "Apply the central inertia in world axes"
    input Real frame[4], principal[3], vectorInWorld[3];
    output Real result[3];
  algorithm
    result := Kinematics.rotate(frame,principal .* inverseRotate(frame,vectorInWorld));
  end inertiaVector;

  function spatialInertia "Pack the symmetric rotational block, first moment and mass about the root"
    input Real frame[4], principal[3], c[3], mass;
    output Real packed[10];
  protected
    Real x[3], y[3], z[3], cc, yy, spread;
  algorithm
    x := Kinematics.rotate(frame,{1,0,0});
    y := Kinematics.rotate(frame,{0,1,0});
    z := Kinematics.rotate(frame,{0,0,1});
    // Reuse the rounded middle square for both the norm and its diagonal correction.
    yy := c[2]*c[2];
    cc := fma(c[3],c[3],fma(c[1],c[1],yy));
    for i in 1:3 loop
      spread := if i == 2 then cc-yy else fma(-c[i],c[i],cc);
      packed[i] := fma(mass,spread,
        dot3(principal .* {x[i],y[i],z[i]},{x[i],y[i],z[i]}));
    end for;
    packed[4] := fma(-mass*c[1],c[2],dot3(principal .* {x[1],y[1],z[1]},{x[2],y[2],z[2]}));
    packed[5] := fma(-mass*c[1],c[3],dot3(principal .* {x[1],y[1],z[1]},{x[3],y[3],z[3]}));
    packed[6] := fma(-mass*c[2],c[3],dot3(principal .* {x[2],y[2],z[2]},{x[3],y[3],z[3]}));
    packed[7:9] := mass*c;
    packed[10] := mass;
  end spatialInertia;

  function applyInertia "Momentum of one motion subspace about the root"
    input Real packed[10], angular[3], linear[3];
    output Real moment[3], force[3];
  protected
    Real hw[3];
  algorithm
    moment := {dot3({packed[1],packed[4],packed[5]},angular),
      dot3({packed[4],packed[2],packed[6]},angular),
      dot3({packed[5],packed[6],packed[3]},angular)}+vectorProduct(packed[7:9],linear);
    hw := vectorProduct(packed[7:9],angular);
    force := {fma(packed[10],linear[i],-hw[i]) for i in 1:3};
  end applyInertia;

  function inverseDynamics "Bias forces and composite subtree inertias of a parent-first hinge tree"
    input Integer parent[:];
    input Real position[size(parent,1),3], orientation[size(parent,1),4];
    input Real axis[size(parent,1)-1,3] "World axes through the body origins";
    input Real bodyMass[size(parent,1)], center[size(parent,1),3];
    input Real principal[size(parent,1),3], inertiaOrientation[size(parent,1),4];
    input Real speed[size(parent,1)+5], gravity[3];
    output Real bias[size(parent,1)+5], composite[size(parent,1),10];
  protected
    Integer p, child, first[size(parent,1)], sibling[size(parent,1)];
    Real omega[size(parent,1),3], alpha[size(parent,1),3], acceleration[size(parent,1),3];
    Real force[size(parent,1),3], moment[size(parent,1),3];
    Real r[3], c[3], w[3], frame[4];
  algorithm
    omega := zeros(size(parent,1),3);
    alpha := zeros(size(parent,1),3);
    acceleration := zeros(size(parent,1),3);
    force := zeros(size(parent,1),3);
    moment := zeros(size(parent,1),3);
    composite := zeros(size(parent,1),10);
    omega[1,:] := Kinematics.rotate(orientation[1,:],speed[4:6]);
    acceleration[1,:] := -gravity;
    first := fill(0,size(parent,1));
    sibling := fill(0,size(parent,1));
    for b in 2:size(parent,1) loop
      p := parent[b];
      assert(p >= 1 and p < b, "Expected a floating root and parent-first hinges");
      r := position[b,:]-position[p,:];
      w := axis[b-1,:]*speed[b+5];
      omega[b,:] := omega[p,:]+w;
      alpha[b,:] := alpha[p,:]+vectorProduct(omega[p,:],w);
      acceleration[b,:] := acceleration[p,:]+vectorProduct(alpha[p,:],r)
        +vectorProduct(omega[p,:],vectorProduct(omega[p,:],r));
    end for;
    for b in size(parent,1):-1:1 loop
      c := Kinematics.rotate(orientation[b,:],center[b,:]);
      frame := Kinematics.product(orientation[b,:],inertiaOrientation[b,:]);
      force[b,:] := bodyMass[b]*(acceleration[b,:]+vectorProduct(alpha[b,:],c)
        +vectorProduct(omega[b,:],vectorProduct(omega[b,:],c)));
      moment[b,:] := inertiaVector(frame,principal[b,:],alpha[b,:])
        +vectorProduct(omega[b,:],inertiaVector(frame,principal[b,:],omega[b,:]))
        +vectorProduct(c,force[b,:]);
      composite[b,:] := spatialInertia(frame,principal[b,:],position[b,:]+c-position[1,:],bodyMass[b]);
      // Descending traversal prepends each child, preserving ascending accumulation order.
      child := first[b];
      while child > 0 loop
        r := position[child,:]-position[b,:];
        force[b,:] := force[b,:]+force[child,:];
        moment[b,:] := moment[b,:]+(moment[child,:]+vectorProduct(r,force[child,:]));
        composite[b,:] := composite[b,:]+composite[child,:];
        child := sibling[child];
      end while;
      if b > 1 then
        p := parent[b];
        sibling[b] := first[p];
        first[p] := b;
        bias[b+5] := dot3(axis[b-1,:],moment[b,:]);
      end if;
    end for;
    bias[1:3] := force[1,:];
    bias[4:6] := inverseRotate(orientation[1,:],moment[1,:]);
  end inverseDynamics;

  function massAndBias "Composite rigid-body matrix and bias in world linear and local angular coordinates"
    input Integer parent[:];
    input Real position[size(parent,1),3], orientation[size(parent,1),4];
    input Real rotation[size(parent,1),3,3], axis[size(parent,1)-1,3];
    input Real bodyMass[size(parent,1)], center[size(parent,1),3];
    input Real principal[size(parent,1),3], inertiaOrientation[size(parent,1),4];
    input Real armature[size(parent,1)-1], speed[size(parent,1)+5], gravity[3];
    output Real mass[size(speed,1),size(speed,1)], bias[size(speed,1)];
  protected
    Real composite[size(parent,1),10], angular[size(speed,1),3], linear[size(speed,1),3];
    Real moment[3], force[3];
    Integer b, ancestor;
  algorithm
    (bias,composite) := inverseDynamics(parent,position,orientation,axis,bodyMass,center,
      principal,inertiaOrientation,speed,gravity);
    angular := zeros(size(speed,1),3);
    linear := zeros(size(speed,1),3);
    linear[1:3,:] := identity(3);
    angular[4:6,:] := transpose(rotation[1,:,:]);
    for j in 7:size(speed,1) loop
      angular[j,:] := axis[j-6,:];
      linear[j,:] := vectorProduct(axis[j-6,:],position[1,:]-position[j-5,:]);
    end for;
    mass := zeros(size(speed,1),size(speed,1));
    for j in 1:size(speed,1) loop
      b := max(1,j-5);
      (moment,force) := applyInertia(composite[b,:],angular[j,:],linear[j,:]);
      for i in 1:min(6,j) loop
        mass[j,i] := dot3(angular[i,:],moment)+dot3(linear[i,:],force);
        mass[i,j] := mass[j,i];
      end for;
      if j > 6 then
        mass[j,j] := dot3(angular[j,:],moment)+dot3(linear[j,:],force)+armature[j-6];
        ancestor := parent[b];
        while ancestor > 1 loop
          mass[j,ancestor+5] := dot3(angular[ancestor+5,:],moment)+dot3(linear[ancestor+5,:],force);
          mass[ancestor+5,j] := mass[j,ancestor+5];
          ancestor := parent[ancestor];
        end while;
      end if;
    end for;
  end massAndBias;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.MultiBodyLie.RootFrame.massAndBias\">massAndBias</a>
when each body has a mass, centre offset, three principal moments and a separate
orientation for the inertia axes. The first three root speeds are linear in world
coordinates and the next three angular in body coordinates. Append the joint rates.</p>
<p>For spatial inertia matrices already expressed at the body origins, see
<a href=\"modelica://Rumoca.MultiBodyLie.CenterOfMassFrame\">CenterOfMassFrame</a>.</p>
</html>"));
end RootFrame;
