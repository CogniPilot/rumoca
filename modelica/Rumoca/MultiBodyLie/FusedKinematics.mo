// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Adapted from NablaEngine g1_engine/source.py, Copyright 2026 The NablaEngine Authors.
// https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/g1_engine/source.py
within Rumoca.MultiBodyLie;
// Floating step adapted from the same revision of g1_engine/step.py.
package FusedKinematics "Floating hinge tree with explicit quaternion rounding order"
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;

  function normSquared "Squared length in the free-joint reduction order"
    input Real q[4];
    output Real square;
  algorithm
    square := Rumoca.LinearAlgebra.FusedProducts.dot4(q,q);
    assert(square > 0, "Invalid free-joint orientation");
  end normSquared;

  function product "Compose scalar-first quaternions without intermediate normalization"
    input Real a[4], b[4];
    input Boolean roundFirstProduct = false "Round a[1]*b[2] before the sum of the first two vector terms";
    output Real q[4];
  algorithm
    q[1] := fma(-a[4],b[4],fma(-a[3],b[3],fma(a[1],b[1],-(a[2]*b[2]))));
    q[2] := fma(-a[4],b[3],fma(a[3],b[4],if roundFirstProduct then
      fma(a[2],b[1],a[1]*b[2]) else fma(a[1],b[2],a[2]*b[1])));
    q[3] := fma(a[4],b[2],fma(a[3],b[1],fma(a[1],b[3],-(a[2]*b[4]))));
    q[4] := fma(a[4],b[1],fma(-a[3],b[2],fma(a[1],b[4],a[2]*b[3])));
  end product;

  function floatingStep "Translate in world axes, rotate by the local angular velocity and advance hinges"
    replaceable function inverseRoot = Rumoca.LinearAlgebra.ColumnCholesky.inverseSquareRoot;
    input Real q[:], v[size(q,1)-1], step;
    output Real advanced[size(q,1)];
  protected
    Real speed, halfAngle, sine, increment[4], nextOrientation[4];
  algorithm
    assert(size(q,1) >= 7 and step > 0, "Invalid floating step");
    advanced := q;
    for i in 1:3 loop
      advanced[i] := fma(step,v[i],q[i]);
    end for;
    speed := sqrt(fma(v[6],v[6],fma(v[4],v[4],v[5]*v[5])));
    if speed > 0 then
      halfAngle := 0.5*(step*speed);
      sine := sin(halfAngle);
      increment := {cos(halfAngle),sine*v[4]/speed,sine*v[5]/speed,sine*v[6]/speed};
      nextOrientation := product(q[4:7],increment,true);
      advanced[4:7] := nextOrientation*inverseRoot(normSquared(nextOrientation));
    end if;
    for i in 7:size(v,1) loop
      advanced[i+1] := fma(step,v[i],q[i+1]);
    end for;
  end floatingStep;

  function rotate "Apply the quaternion using a twice-crossed vector"
    input Real q[4], v[3];
    output Real result[3];
  protected
    Real t[3];
  algorithm
    t := 2*{fma(q[3],v[3],-(q[4]*v[2])),fma(q[4],v[1],-(q[2]*v[3])),
      fma(q[2],v[2],-(q[3]*v[1]))};
    result[1] := fma(-q[4],t[2],fma(q[3],t[3],fma(q[1],t[1],v[1])));
    result[2] := fma(-q[2],t[3],fma(q[4],t[1],fma(q[1],t[2],v[2])));
    result[3] := fma(-q[3],t[1],fma(q[2],t[2],fma(q[1],t[3],v[3])));
  end rotate;

  function poses "Body origins, orientations, world hinge axes and body frames"
    input Integer parent[:];
    input Real offset[size(parent,1)-1,3], mount[size(parent,1)-1,4], axis[size(parent,1)-1,3];
    input Real q[size(parent,1)+6] "World translation, quaternion, then one angle per hinge";
    input Real inverseNorm "Reciprocal norm of q[4:7] with the deployment's rounding";
    output Real position[size(parent,1),3], orientation[size(parent,1),4];
    output Real worldAxis[size(parent,1)-1,3], rotation[size(parent,1),3,3];
  protected
    Integer p;
    Real base[4], turn[4], angle;
  algorithm
    position := zeros(size(parent,1),3);
    orientation := zeros(size(parent,1),4);
    position[1,:] := q[1:3];
    orientation[1,:] := q[4:7]*inverseNorm;
    for j in 1:size(parent,1)-1 loop
      p := parent[j+1];
      assert(p >= 1 and p <= j, "Expected a parent-first hinge tree");
      position[j+1,:] := position[p,:]+rotate(orientation[p,:],offset[j,:]);
      base := product(orientation[p,:],mount[j,:]);
      angle := 0.5*q[j+7];
      turn := cat(1,{cos(angle)},sin(angle)*axis[j,:]);
      orientation[j+1,:] := product(base,turn);
      worldAxis[j,:] := rotate(orientation[j+1,:],axis[j,:]);
    end for;
    for i in 1:size(parent,1) loop
      rotation[i,:,1] := rotate(orientation[i,:],{1,0,0});
      rotation[i,:,2] := rotate(orientation[i,:],{0,1,0});
      rotation[i,:,3] := rotate(orientation[i,:],{0,0,1});
    end for;
  end poses;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://Rumoca.MultiBodyLie.FusedKinematics.poses\">poses</a> maps the
floating pose and hinge angles to body frames and world hinge axes. Pack the world
translation first, then the quaternion and one angle per joint. The separate
<code>inverseNorm</code> is the reciprocal norm of the four quaternion entries alone.
Recompute it when those entries change.</p>
</html>"));
end FusedKinematics;
