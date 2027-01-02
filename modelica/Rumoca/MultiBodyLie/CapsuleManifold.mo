// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Adapted from NablaEngine g1_engine/step.py, Copyright 2026 The NablaEngine Authors.
// https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/g1_engine/step.py
// Collision primitives derived from MuJoCo Warp (357a75d, collision_primitive_core.py,
// math.py), Copyright 2025 The Newton Developers, and MuJoCo,
// Copyright DeepMind Technologies Limited. Modified for Modelica, horizontal
// floor, capsules specified by local frames and zero contact margin.
within Rumoca.MultiBodyLie;
package CapsuleManifold "Zero-margin contacts for spheres, capsules and a horizontal floor"
  import Pose = Rumoca.MultiBodyLie.FusedKinematics;
  import dot3 = Rumoca.LinearAlgebra.FusedProducts.dot3;
  import vectorProduct = Rumoca.LinearAlgebra.FusedProducts.vectorProduct;
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;
  function frame "Normal and a deterministic orthogonal pair of tangents"
    input Real normal[3];
    output Real basis[3,3];
  protected
    Real tangent[3], projection;
  algorithm
    tangent := if abs(normal[2]) < 0.5 then {0,1,0} else {0,0,1};
    projection := dot3(normal,tangent);
    tangent := {fma(-normal[i],projection,tangent[i]) for i in 1:3};
    basis[1,:] := normal;
    basis[2,:] := tangent/sqrt(dot3(tangent,tangent));
    basis[3,:] := vectorProduct(normal,basis[2,:]);
  end frame;

  function floorWitness "Evaluate a selected endpoint without repeating contact selection"
    input Real center[3], axis[3], halfLength, radius;
    input Integer endpoint "Zero-based endpoint in the manifold";
    output Real witness[13] "Point, normal, both tangents and signed gap";
  protected
    Real normal[3], tangent[3], endPoint[3], squared, gap;
  algorithm
    normal := {0,0,1};
    // The frame uses the unit axis, independently of the capsule length.
    tangent := {axis[1],axis[2],0};
    squared := dot3(tangent,tangent);
    tangent := if halfLength > 0 and sqrt(squared) >= 0.5
      then tangent/sqrt(squared) else {0,1,0};
    endPoint := center+(1-2*endpoint)*(axis*halfLength);
    gap := endPoint[3]-radius;
    witness := cat(1,{endPoint[1],endPoint[2],endPoint[3]-fma(0.5,gap,radius)},
      normal,tangent,vectorProduct(normal,tangent),{gap});
  end floorWitness;

  function floorPoints "One sample per distinct end. Use the projected shaft when well conditioned"
    input Real center[3], axis[3], halfLength, radius;
    output Integer count;
    output Real point[2,3], basis[2,3,3], gap[2];
    output Integer slot[2];
  protected
    Real witness[13];
  algorithm
    count := 0;
    point := zeros(2,3);
    basis := zeros(2,3,3);
    gap := zeros(2);
    slot := fill(0,2);
    for e in 1:(if halfLength > 0 then 2 else 1) loop
      witness := floorWitness(center,axis,halfLength,radius,e-1);
      if witness[13] < 0 then
        count := count+1;
        gap[count] := witness[13];
        point[count,:] := witness[1:3];
        basis[count,1,:] := witness[4:6];
        basis[count,2,:] := witness[7:9];
        basis[count,3,:] := witness[10:12];
        slot[count] := e-1;
      end if;
    end for;
  end floorPoints;

  function closest "Clamped segment fractions in [-1,1], including degenerate sphere axes"
    input Real aa, ab, bb, u, v, determinant;
    input Integer candidate "Zero for the unique solution or 1..4 for parallel endpoints";
    output Real x, y;
  algorithm
    if aa == 0 then
      x := 0;
      y := if bb == 0 then 0 else min(1,max(-1,v/bb));
    elseif bb == 0 then
      x := min(1,max(-1,u/aa));
      y := 0;
    elseif candidate == 0 then
      x := fma(bb,u,-ab*v)/determinant;
      y := fma(aa,v,-ab*u)/determinant;
      if abs(x) > 1 then
        x := min(1,max(-1,x));
        y := (v-ab*x)/bb;
      end if;
      if abs(y) > 1 then
        y := min(1,max(-1,y));
        x := min(1,max(-1,(u-ab*y)/aa));
      end if;
    elseif candidate <= 2 then
      x := 3-2*candidate;
      y := min(1,max(-1,(v-ab*x)/bb));
    else
      y := 7-2*candidate;
      x := min(1,max(-1,(u-ab*y)/aa));
    end if;
  end closest;

  function projectionDenominator "Squared length used by the contact projection and its derivative"
    input Real segment[3];
    input Boolean regularize;
    output Real gamma;
  algorithm
    // NablaEngine 1.0.5 forest_engine/step.py (Apache-2.0, The NablaEngine
    // Authors) adds a squared length to the denominator before clipping.
    gamma := dot3(segment,segment) + (if regularize then 1e-6 else 0.0);
  end projectionDenominator;

  function segmentPoint "Closest point on a capsule shaft to a sphere center"
    input Real sphere[3], center[3], axis[3], halfLength;
    input Boolean regularize = false "Use the regularized sphere-capsule projection";
    output Real point[3];
  protected
    Real base[3], segment[3], s;
  algorithm
    base := {fma(-axis[i],halfLength,center[i]) for i in 1:3};
    segment := (2*axis)*halfLength;
    s := min(1,max(0,dot3(sphere-base,segment)/max(projectionDenominator(segment,regularize),1e-30)));
    point := {fma(s,segment[i],base[i]) for i in 1:3};
  end segmentPoint;

  function pairPoints "Two contacts at most for parallel axes, one for other pairs"
    input Real centerA[3], axisA[3], lengthA, radiusA;
    input Real centerB[3], axisB[3], lengthB, radiusB;
    input Boolean regularize = false;
    output Integer count;
    output Real point[2,3], basis[2,3,3], gap[2];
    output Integer slot[2];
  protected
    Real aa, ab, bb, u, v, determinant, x, y, length, distance;
    Real delta[3], a[3], b[3], halfA[3], halfB[3], normal[3], hp;
    Integer candidates, touching;
  algorithm
    count := 0;
    point := zeros(2,3);
    basis := zeros(2,3,3);
    gap := zeros(2);
    slot := fill(0,2);
    delta := centerA-centerB;
    halfA := axisA*lengthA;
    halfB := axisB*lengthB;
    aa := dot3(halfA,halfA);
    ab := -dot3(halfA,halfB);
    bb := dot3(halfB,halfB);
    u := -dot3(halfA,delta);
    v := dot3(halfB,delta);
    determinant := fma(aa,bb,-ab*ab);
    candidates := if aa > 0 and bb > 0 and abs(determinant) < 1e-15 then 4 else 1;
    touching := 0;
    for e in 1:candidates loop
      if aa == 0 then
        a := centerA;
        b := segmentPoint(centerA,centerB,axisB,lengthB,regularize);
      elseif bb == 0 then
        a := segmentPoint(centerB,centerA,axisA,lengthA,regularize);
        b := centerB;
      else
        (x,y) := closest(aa,ab,bb,u,v,determinant,if candidates == 1 then 0 else e);
        a := {fma(x,halfA[i],centerA[i]) for i in 1:3};
        b := {fma(y,halfB[i],centerB[i]) for i in 1:3};
      end if;
      delta := b-a;
      length := sqrt(dot3(delta,delta));
      distance := length-(radiusA+radiusB);
      if distance <= 0 then
        touching := touching+1;
        if distance < 0 then
          count := count+1;
          normal := if length > 0 then delta/length else {1,0,0};
          hp := fma(0.5,distance,radiusA);
          point[count,:] := {fma(normal[i],hp,a[i]) for i in 1:3};
          basis[count,:,:] := frame(normal);
          gap[count] := distance;
          slot[count] := e-1;
        end if;
        if touching == 2 then
          break;
        end if;
      end if;
    end for;
  end pairPoints;

  function candidates "Compact the padded broad phase in pair order"
    input Real center[:,3], bound[size(center,1)];
    input Integer pair[:,2];
    output Integer ids[size(pair,1)], count;
  protected
    Integer a, b;
    Real delta[3], r;
    Boolean keep;
  algorithm
    ids := fill(0,size(pair,1));
    count := 0;
    for k in 1:size(pair,1) loop
      a := pair[k,1];
      b := pair[k,2];
      if a == 0 then
        keep := center[b,3] <= fma(bound[b],1+1e-5,1e-6);
      else
        delta := center[b,:]-center[a,:];
        r := bound[a]+bound[b];
        keep := dot3(delta,delta) <= fma(r*r,1+1e-5,1e-12);
      end if;
      if keep then
        count := count+1;
        ids[count] := k;
      end if;
    end for;
  end candidates;

  function collect "Order candidates within each batch before expanding contact endpoints"
    input Integer capacity;
    input Real position[:,3], orientation[size(position,1),4];
    input Integer body[:];
    input Real localCenter[size(body,1),3], localOrientation[size(body,1),4];
    input Real halfLength[size(body,1)], radius[size(body,1)];
    input Integer pair[:,2] "Geometry zero denotes the fixed floor on the first side";
    output Integer count;
    output Integer bodyPair[capacity,2], pairId[capacity], slot[capacity];
    output Real point[capacity,3], basis[capacity,3,3], gap[capacity];
  protected
    Real center[size(body,1),3], shaft[size(body,1),3], bound[size(body,1)];
    Real points[2,3], frames[2,3,3], distances[2], delta[3];
    Integer a, b, link, hits, slots[2], precedence[capacity], rankKey, dest;
    Integer active[size(pair,1)], n, k, floors, batch;
    Boolean floorFirst;
  algorithm
    count := 0;
    bodyPair := fill(0,capacity,2);
    precedence := fill(0,capacity);
    pairId := fill(0,capacity);
    slot := fill(0,capacity);
    point := zeros(capacity,3);
    basis := zeros(capacity,3,3);
    gap := zeros(capacity);
    points := zeros(2,3);
    frames := zeros(2,3,3);
    distances := zeros(2);
    slots := fill(0,2);
    for g in 1:size(body,1) loop
      link := body[g];
      center[g,:] := position[link,:]+Pose.rotate(orientation[link,:],localCenter[g,:]);
      shaft[g,:] := Pose.rotate(
        Pose.product(orientation[link,:],localOrientation[g,:]),{0,0,1});
      bound[g] := radius[g]+halfLength[g];
    end for;
    (active,n) := candidates(center,bound,pair);
    floorFirst := true;
    for candidate in 1:size(pair,1) loop
      if candidate > n then
        break;
      end if;
      if mod(candidate-1,32) == 0 then
        batch := min(32,n-candidate+1);
        floors := 0;
        for i in 1:32 loop
          if i > batch then
            break;
          end if;
          if pair[active[candidate+i-1],1] == 0 then
            floors := floors+1;
          end if;
        end for;
        // In the observed split forward the smaller branch appends first.
        // Resolve ties in favor of body pairs. This affects ordering only.
        floorFirst := 2*floors < batch;
      end if;
      k := active[candidate];
      a := pair[k,1];
      b := pair[k,2];
      hits := 0;
      if a == 0 then
        if center[b,3] <= bound[b] then
          (hits,points,frames,distances,slots) := floorPoints(center[b,:],shaft[b,:],halfLength[b],radius[b]);
        end if;
      else
        delta := center[b,:]-center[a,:];
        if dot3(delta,delta) <= (bound[a]+bound[b])^2 then
          (hits,points,frames,distances,slots) := pairPoints(center[a,:],shaft[a,:],halfLength[a],radius[a],
            center[b,:],shaft[b,:],halfLength[b],radius[b]);
        end if;
      end if;
      for p in 1:2 loop
        if p > hits then
          break;
        end if;
        assert(count < capacity, "Contact manifold exceeds the allocated capacity");
        if count < capacity then
          count := count+1;
          // Visit the first endpoint across all pairs before the second. The
          // ordering is stable even when only the second endpoint touches.
          rankKey := 8*div(candidate-1,32)+(if (a == 0) == floorFirst then 0 else 4)+slots[p];
          dest := count;
          while dest > 1 loop
            if precedence[dest-1] <= rankKey then
              break;
            end if;
            precedence[dest] := precedence[dest-1];
            bodyPair[dest,:] := bodyPair[dest-1,:];
            pairId[dest] := pairId[dest-1];
            slot[dest] := slot[dest-1];
            point[dest,:] := point[dest-1,:];
            basis[dest,:,:] := basis[dest-1,:,:];
            gap[dest] := gap[dest-1];
            dest := dest-1;
          end while;
          precedence[dest] := rankKey;
          bodyPair[dest,1] := if a == 0 then 0 else body[a];
          bodyPair[dest,2] := body[b];
          pairId[dest] := k;
          slot[dest] := slots[p];
          point[dest,:] := points[p,:];
          basis[dest,:,:] := frames[p,:,:];
          gap[dest] := distances[p];
        end if;
      end for;
    end for;
    annotation(Documentation(info="<html>
<p>Allocate space for expanded contact points, since a pair can contribute more than one
endpoint. Read the first <code>count</code> rows of the result. Use
<code>bodyPair</code> to apply loads and <code>pairId</code> to look up the source
geometry pair.</p>
</html>"));
  end collect;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://Rumoca.MultiBodyLie.CapsuleManifold.collect\">collect</a> takes
pairs of geometry indices. Reserve zero on the first side for the fixed floor. A body
may carry several geometries, so keep the pair identifier and endpoint slot when
associating contacts between steps.</p>
</html>"));
end CapsuleManifold;
