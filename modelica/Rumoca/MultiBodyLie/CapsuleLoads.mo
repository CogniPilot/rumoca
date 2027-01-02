// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Adapted from NablaEngine forest_engine/{adjoint_contact,contact_vjp}.py, Copyright 2026 The NablaEngine Authors.
// https://github.com/sailab-ai/NablaEngine/tree/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/forest_engine
within Rumoca.MultiBodyLie;
package CapsuleLoads "Contact gradients on the accepted sphere and capsule features"
  import dot3 = Rumoca.LinearAlgebra.FusedProducts.dot3;
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;
  import crossProduct = Rumoca.LinearAlgebra.FusedProducts.vectorProduct;

  function floorLoad "Pull the accepted plane-capsule contact back to its center and shaft"
    input Real pose[8], frame[13];
    input Integer endpoint;
    input Real seed[13];
    output Real load[6];
  protected
    Real beta, tangent[3], total[3], along;
  algorithm
    load[1:3] := seed[1:3];
    load[3] := seed[3]+fma(-0.5,seed[3],seed[13]);
    load[4:6] := (1-2*endpoint)*pose[7]*load[1:3];
    beta := sqrt(dot3({pose[4],pose[5],0},{pose[4],pose[5],0}));
    if pose[7]>0 and beta>=0.5 then
      tangent := frame[7:9];
      total := crossProduct(seed[10:12],frame[4:6])+seed[7:9];
      along := dot3(tangent,total);
      for k in 1:2 loop
        load[k+3] := load[k+3]+fma(-tangent[k],along,total[k])/beta;
      end for;
    end if;
    load[4:6] := crossProduct(pose[4:6],load[4:6]);
  end floorLoad;


  function frameLoad "Tangent space projection for the deterministic contact basis"
    input Real frame[9], seed[9];
    output Real load[3];
  protected
    Real n[3], b[3], pole[3], tangent[3], cot[3], h, beta, along, turn[3];
    Boolean useY;
  algorithm
    n := frame[1:3];
    b := frame[4:6];
    useY := abs(n[2])<0.5;
    pole := if useY then {0,1,0} else {0,0,1};
    h := if useY then n[2] else n[3];
    tangent := {fma(-h,n[k],pole[k]) for k in 1:3};
    beta := sqrt(dot3(tangent,tangent));
    cot := crossProduct(seed[7:9],n)+seed[4:6];
    along := dot3(b,cot);
    cot := {fma(-b[k],along,cot[k])/beta for k in 1:3};
    turn := crossProduct(b,seed[7:9]);
    load := {fma(-h,cot[k],seed[k]+turn[k]) for k in 1:3};
    load := load-pole*dot3(n,cot);
  end frameLoad;

  function centers "Position and normal gradients of two closest points"
    input Real witness[13], seed[13], radius, separation;
    input Boolean regularize;
    output Real load[6];
  protected
    Real n[3], normalBar[3], halfOffset, radial, reciprocal, parallel;
  algorithm
    n := witness[4:6];
    radial := fma(0.5,dot3(n,seed[1:3]),seed[13]);
    halfOffset := fma(0.5,witness[13],radius);
    normalBar := frameLoad(witness[4:12],seed[4:12]);
    normalBar := {fma(halfOffset,seed[k],normalBar[k]) for k in 1:3};
    parallel := dot3(n,normalBar);
    reciprocal := if separation==0 or (regularize and separation<1e-3) then 0.0 else 1/separation;
    load[4:6] := if separation>0 then
      {fma(n[k],radial,reciprocal*fma(-n[k],parallel,normalBar[k])) for k in 1:3} else zeros(3);
    load[1:3] := seed[1:3]-load[4:6];
  end centers;

  function sphereSegment "Project to the selected part of a finite segment"
    input Real a[8], b[8], witness[13], seed[13];
    input Boolean regularize;
    input Boolean regularizeProjection = regularize "Use the forward segment denominator";
    output Real load[12];
  protected
    Real base[3], segment[3], offset[3], point[3], gap[3], pair[6], shaft[3];
    Real gamma, raw, t, bar, dAlpha, dGamma;
  algorithm
    base := {fma(-b[k+3],b[7],b[k]) for k in 1:3};
    segment := (2*b[4:6])*b[7];
    offset := a[1:3]-base;
    gamma := Rumoca.MultiBodyLie.CapsuleManifold.projectionDenominator(segment,regularizeProjection);
    raw := dot3(offset,segment)/max(gamma,1e-30);
    t := min(1,max(0,raw));
    point := {fma(t,segment[k],base[k]) for k in 1:3};
    gap := point-a[1:3];
    pair := centers(witness,seed,a[8],sqrt(dot3(gap,gap)),regularize);
    shaft := t*pair[4:6];
    if raw>=0 and raw<1 and gamma>0 then
      bar := dot3(segment,pair[4:6]);
      dAlpha := bar/gamma;
      dGamma := -t*bar/gamma;
      for k in 1:3 loop
        pair[k] := fma(dAlpha,segment[k],pair[k]);
        pair[k+3] := fma(-dAlpha,segment[k],pair[k+3]);
        shaft[k] := shaft[k]+fma(dAlpha,offset[k],2*dGamma*segment[k]);
      end for;
    end if;
    shaft := b[7]*(2*shaft-pair[4:6]);
    load := cat(1,pair[1:3],zeros(3),pair[4:6],crossProduct(b[4:6],shaft));
  end sphereSegment;

  function movingNormal "Differentiate the common perpendicular of two sliding shafts"
    replaceable function inverseRoot = Rumoca.LinearAlgebra.ColumnCholesky.inverseSquareRoot;
    input Real a[3], b[3], w[3], area2, xy[2], radius, witness[13], seed[13];
    input Boolean rotateNormal;
    output Real load[12];
  protected
    Real radial, n[3], halfOffset, total[3], parallel, direction, tangent[3], u[3], v[3];
  algorithm
    n := witness[4:6];
    halfOffset := fma(0.5,witness[13],radius);
    radial := fma(0.5,dot3(n,seed[1:3]),seed[13]);
    total := frameLoad(witness[4:12],seed[4:12]);
    total := {fma(halfOffset,seed[k],total[k]) for k in 1:3};
    parallel := dot3(n,total);
    direction := if not rotateNormal then 0.0 else
      (if dot3(n,w)<0 then -1.0 else 1.0)*inverseRoot(area2);
    tangent := {direction*fma(-n[k],parallel,total[k]) for k in 1:3};
    u := crossProduct(b,tangent);
    v := crossProduct(tangent,a);
    load[7:9] := n*radial;
    load[1:3] := seed[1:3]-load[7:9];
    load[4:6] := {fma(xy[1],load[k],u[k]) for k in 1:3};
    load[10:12] := {fma(xy[2],load[6+k],v[k]) for k in 1:3};
  end movingNormal;

  function segmentPair "Implicit adjoint of the active rows of the symmetric closest-point system"
    replaceable function projection = Rumoca.MultiBodyLie.CapsuleLoads.movingNormal;
    input Real a[8], b[8], witness[13], seed[13], xy[2];
    input Boolean regularize;
    output Real load[12];
  protected
    Real u[3], v[3], w[3], delta[3], gap[3], separation, area2, aa, ab, bb, det;
    Real pair[6], start[12], first, second, z1, z2, da, db, dc, d[3], du[3], dv[3];
    Boolean free1, free2, independent, sliding;
  algorithm
    delta := a[1:3]-b[1:3];
    u := a[4:6]*a[7];
    v := b[4:6]*b[7];
    aa := dot3(u,u);
    ab := -dot3(u,v);
    bb := dot3(v,v);
    w := crossProduct(u,v);
    area2 := dot3(w,w);
    independent := area2>1e-12*aa*bb;
    gap := {fma(xy[2],v[k],b[k])-fma(xy[1],u[k],a[k]) for k in 1:3};
    separation := sqrt(dot3(gap,gap));
    free1 := abs(xy[1])<1;
    free2 := abs(xy[2])<1;
    if regularize and free1 and free2 and area2<1.2e-3*aa*bb then
      free1 := false;
      free2 := false;
    end if;
    sliding := free1 and free2 and independent and separation>0;
    if sliding then
      start := projection(u,v,w,area2,xy,a[8],witness,seed,not regularize or separation>=1e-3);
      first := dot3(u,seed[1:3]);
      second := 0;
    else
      pair := centers(witness,seed,a[8],separation,regularize);
      start := cat(1,pair[1:3],xy[1]*pair[1:3],pair[4:6],xy[2]*pair[4:6]);
      first := if free1 then dot3(u,pair[1:3]) else 0.0;
      second := if free2 then dot3(v,pair[4:6]) else 0.0;
    end if;
    det := if independent then area2 else fma(aa,bb,-ab*ab);
    if free1 and free2 and det<>0 then
      z1 := fma(bb,first,-ab*second)/det;
      z2 := fma(aa,second,-ab*first)/det;
    else
      z1 := if free1 and aa>0 then first/aa else 0.0;
      z2 := if free2 and bb>0 then second/bb else 0.0;
    end if;
    da := -z1*xy[1];
    db := -fma(z1,xy[2],z2*xy[1]);
    dc := -z2*xy[2];
    for k in 1:3 loop
      du[k] := start[3+k]+fma(-z1,delta[k],fma(2*da,u[k],-db*v[k]));
      dv[k] := start[9+k]+fma(z2,delta[k],fma(2*dc,v[k],-db*u[k]));
      d[k] := fma(z2,v[k],-z1*u[k]);
    end for;
    load := cat(1,start[1:3]+d,crossProduct(u,du),start[7:9]-d,crossProduct(v,dv));
  end segmentPair;

  function pairLoad "World forces and moments at the two ordered geometry centers"
    replaceable function segments = Rumoca.MultiBodyLie.CapsuleLoads.segmentPair;
    input Real a[8], b[8], xy[2], witness[13], seed[13];
    input Boolean regularize;
    input Boolean regularizeProjection = regularize "Use the forward segment denominator";
    output Real load[12];
  algorithm
    if a[7]==0 then
      load := sphereSegment(a,b,witness,seed,regularize,regularizeProjection);
    elseif b[7]==0 then
      load := sphereSegment(b,a,cat(1,witness[1:3],-witness[4:6],witness[7:9],-witness[10:12],{witness[13]}),
        cat(1,seed[1:3],-seed[4:6],seed[7:9],-seed[10:12],{seed[13]}),regularize,regularizeProjection);
      load := cat(1,load[7:12],load[1:6]);
    else
      load := segments(a,b,witness,seed,xy,regularize);
    end if;
  end pairLoad;
  annotation(Documentation(info="<html>
<p>These functions propagate sensitivities of capsule contacts back to the two shapes.
Pass the witness and its sensitivity weights to
<a href=\"modelica://Rumoca.MultiBodyLie.CapsuleLoads.pairLoad\">pairLoad</a> in the
same geometry order as the forward calculation. The moments refer to the geometry
centres.</p>
<p>If the forward projection used a regularized segment denominator, use the same choice
for <code>regularizeProjection</code>. It defaults to the value of
<code>regularize</code>.</p>
</html>"));
end CapsuleLoads;
