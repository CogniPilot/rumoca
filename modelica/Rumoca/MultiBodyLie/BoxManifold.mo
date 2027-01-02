// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Adapted from NablaEngine 1.0.5 forest_engine/{step,model_hooks}.py,
// Copyright 2026 The NablaEngine Authors, https://github.com/sailab-ai/NablaEngine
// Sphere and capsule witnesses derived from MuJoCo Warp, Copyright 2025
// The Newton Developers, and MuJoCo, Copyright DeepMind Technologies Limited.
// Modified for Modelica, a horizontal floor and zero contact margin.
within Rumoca.MultiBodyLie;
package BoxManifold "Contact witnesses on oriented boxes"
  import K = Rumoca.MultiBodyLie.FusedKinematics;
  import M = Rumoca.MultiBodyLie.CapsuleManifold;
  import H = Rumoca.MultiBodyLie.HingeSteps;
  import vectorProduct = Rumoca.LinearAlgebra.FusedProducts.vectorProduct;
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;
  import rotation = Rumoca.LieGroups.SO3.Quat.to_DCM;

  // NablaEngine 1.0.5 forest_engine/step.py pair_order uses the MuJoCo
  // collision table order. Orient each mixed pair after locating its row,
  // preserving the source material and the original body grouping.
  function appendBody "Interleave a free body's contacts and orient spheres before capsules"
    input Integer body[:] "Ordered body ids for non-floor shapes";
    input Integer pair[:,2] "Rows grouped by first body, floor zero";
    input Real halfLength[size(body,1)] = zeros(size(body,1)) "Zero for spheres, positive for capsules";
    output Integer table[size(pair,1)+size(body,1)+1,3] "Pair, followed by original row or zero";
  protected
    Integer owner[size(body,1)+1], source, target, extra, a, b;
    Real lengths[size(body,1)+1];
  algorithm
    table := fill(0,size(pair,1)+size(body,1)+1,3);
    owner := cat(1,{0},body);
    lengths := cat(1,{0.0},halfLength);
    source := 1;
    target := 1;
    extra := size(body,1)+1;
    for i in 1:extra loop
      while source <= size(pair,1) loop
        if owner[1+pair[source,1]] <> owner[i] then
          break;
        end if;
        a := pair[source,1];
        b := pair[source,2];
        table[target,:] := if lengths[a+1] > 0 and lengths[b+1] == 0 then
          {b,a,source} else {a,b,source};
        source := source+1;
        target := target+1;
      end while;
      table[target,:] := {i-1,extra,0};
      target := target+1;
    end for;
    assert(target == size(table,1)+1,"Contact pairs must be grouped by first body");
  end appendBody;

  function pose "World center, scalar-first quaternion and half extents"
    input Real body[7], geometry[10];
    output Real box[10];
  algorithm
    box := cat(1,body[1:3]+K.rotate(body[4:7],geometry[1:3]),
      K.product(body[4:7],geometry[4:7]),geometry[8:10]);
  end pose;

  function cornerSigns "Stable slot numbers with x varying fastest"
    input Integer slot;
    output Real signs[3];
  algorithm
    signs := {if mod(slot,2) == 0 then -1.0 else 1.0,
      if mod(div(slot,2),2) == 0 then -1.0 else 1.0,
      if slot < 4 then -1.0 else 1.0};
  end cornerSigns;

  function floorWitness "One corner against z=0, including positive gaps for separated pairs"
    input Real box[10];
    input Integer slot;
    output Real witness[13];
  protected
    Real point[3];
  algorithm
    point := box[1:3]+K.rotate(box[4:7],cornerSigns(slot).*box[8:10]);
    witness := cat(1,{point[1],point[2],point[3]-0.5*point[3]},
      {0,0,1},{0,1,0},{-1,0,0},{point[3]});
  end floorWitness;

  function cornerLoad "Tangent-space load at a corner of the accepted horizontal plane contact"
    input Real box[10];
    input Integer slot;
    input Real seed[13];
    output Real load[6] "Force and moment about the center of the box";
  protected
    Real delta[3];
  algorithm
    delta := K.rotate(box[4:7],cornerSigns(slot).*box[8:10]);
    load[1:3] := seed[1:3];
    load[3] := seed[3]+fma(-0.5,seed[3],seed[13]);
    load[4:6] := vectorProduct(delta,load[1:3]);
  end cornerLoad;

  function inside "Inward normal of the nearest face, preferring the negative face on ties"
    input Real c[3], half[3];
    output Real normal[3], depth;
  protected
    Real distance;
  algorithm
    depth := 2*(half[1]+half[2]+half[3]);
    normal := zeros(3);
    for i in 1:3 loop
      for side in 1:2 loop
        distance := abs((2*side-3)*half[i]-c[i]);
        if distance < depth then
          depth := distance;
          normal := zeros(3);
          normal[i] := 3-2*side;
        end if;
      end for;
    end for;
  end inside;

  function sphereSurface "Position, inward normal and gap before the friction frame"
    input Real center[3], radius, origin[3], half[3], R[3,3];
    output Real surface[7];
  protected
    Real c[3], closest[3], delta[3], d, depth;
    Real point[3], normal[3], gap;
  algorithm
    // Use world vectors as rows on entry and local vectors as columns on
    // exit. The operand order also fixes which tangent product rounds first.
    c := (center-origin)*R;
    closest := {max(-half[i],min(half[i],c[i])) for i in 1:3};
    delta := closest-c;
    d := sqrt(delta*delta);
    if d <= 1e-15 then
      (normal,depth) := inside(c,half);
      point := c+normal*(radius-depth)/2;
      gap := -depth-radius;
    else
      normal := delta/d;
      point := 0.5*(closest+c+normal*radius);
      gap := d-radius;
    end if;
    surface := cat(1,origin+R*point,R*normal,{gap});
  end sphereSurface;

  function sphereWitness "World-space normal from the sphere toward the box"
    input Real center[3], radius, box[10];
    output Real witness[13] "Point, normal, tangents and signed gap";
  protected
    Real surface[7], basis[3,3];
  algorithm
    surface := sphereSurface(center,radius,box[1:3],box[8:10],rotation(box[4:7]));
    basis := M.frame(surface[4:6]);
    witness := cat(1,surface[1:3],basis[1,:],basis[2,:],basis[3,:],{surface[7]});
  end sphereWitness;

  function ratio "Parallel-axis convention used consistently by both witnesses"
    input Real x, y;
    output Real quotient;
  algorithm
    quotient := x/(if y <> 0 then y else 1e-15);
  end ratio;

  function edge "Closest points between two finite segments in box coordinates"
    input Real pos[3], ha[3], halfLength, half[3], signs[3];
    input Integer axis;
    output Real square, segment, along;
    output Integer bound "Which end of the edge clipped the solution, or 0";
  protected
    Real delta[3], u, v, a, b, c, det, invDet;
  algorithm
    delta := signs.*half;
    delta[axis] := 0;
    delta := delta-pos;
    u := -half[axis]*delta[axis];
    v := ha*delta;
    a := half[axis]*half[axis];
    b := -half[axis]*ha[axis];
    c := halfLength*halfLength;
    det := a*c-b*b;
    square := 1e32;
    segment := 0;
    along := 0;
    bound := 0;
    if abs(det) >= 1e-15 then
      invDet := 1/det;
      along := (c*u-v*b)*invDet;
      segment := (a*v-u*b)*invDet;
      if abs(along) > 1 then
        bound := if along > 1 then 1 else -1;
        along := bound;
        segment := ratio(v-b*bound,c);
      end if;
      if abs(segment) > 1 then
        segment := if segment > 1 then 1.0 else -1.0;
        along := ratio(u-b*segment,a);
        if abs(along) > 1 then
          bound := if along > 1 then 1 else -1;
          along := bound;
        end if;
      end if;
      delta := delta-ha*segment;
      delta[axis] := delta[axis]+half[axis]*along;
      square := delta*delta;
    end if;
  end edge;

  function faceOffset "Clip the shaft to the face footprint"
    input Real pos[3], ha[3], half[3], first;
    input Integer face;
    output Real shift;
  protected
    Real tip[3], inv, du;
  algorithm
    tip := pos+ha*first;
    shift := 2;
    for i in 1:3 loop
      if i <> face then
        inv := ratio(-first,ha[i]);
        for side in 1:2 loop
          du := inv*((3-2*side)*half[i]-tip[i]);
          if du > 0 and du < shift then
            shift := du;
          end if;
        end for;
      end if;
    end for;
    shift := -first*shift;
  end faceOffset;

  function cornerOffset "Clip in the dominant direction at a corner"
    input Real axis[3], ha[3], half[3], first;
    input Boolean opposite[3];
    output Real shift;
  protected
    Integer count, i, j, k;
    Real direction, reach;
  algorithm
    shift := -4;
    count := (if opposite[1] then 1 else 0)+(if opposite[2] then 1 else 0)+(if opposite[3] then 1 else 0);
    if count == 1 or count == 2 then
      direction := if count == 1 then 1.0 else -1.0;
      i := if opposite[1] == (count == 1) then 1 elseif opposite[2] == (count == 1) then 2 else 3;
      j := if i == 3 then 1 else i+1;
      k := 6-i-j;
      if axis[i]*axis[i] > 0.5 then
        reach := 2*ratio(half[i],abs(ha[i]));
        shift := direction*min(1-direction*first,reach);
      else
        reach := 2*min(ratio(half[j],abs(ha[j])),ratio(half[k],abs(ha[k])));
        shift := -direction*min(1+direction*first,reach);
      end if;
    end if;
  end cornerOffset;

  function edgeOffset "Span to the next endpoint or the edge boundary"
    input Real axis[3], ha[3], half[3], first, along;
    input Integer i;
    input Boolean opposite[3];
    output Real shift;
  protected
    Integer j, k;
    Real direction, reach, remaining;
  algorithm
    shift := -4;
    j := if i == 3 then 1 else i+1;
    k := 6-i-j;
    if opposite[j] <> opposite[k] then
      if abs(axis[j]) > abs(axis[k]) then
        k := j;
      end if;
      direction := if opposite[k] then 1.0 else -1.0;
      reach := min(1-direction*first,2*ratio(half[k],abs(ha[k])));
      remaining := if (ha[i] > 0) == opposite[k] then 1-along else 1+along;
      shift := direction*min(reach,half[i]*ratio(remaining,abs(ha[i])));
    end if;
  end edgeOffset;

  function segments "Shaft parameters in [-1,1]. A value below -1 marks an unused slot"
    input Real pos[3], axis[3], halfLength, half[3];
    output Real parameters[2];
  protected
    Real ha[3], tip[3], delta[3], square, best, first, along, signs[3], corner[3];
    Real segment, distance, shift;
    Integer outside, face, isolated, selected, clipped, bound;
    Boolean opposite[3];
  algorithm
    ha := axis*halfLength;
    best := 1e32;
    first := -4;
    face := 0;
    selected := 0;
    clipped := 0;
    corner := zeros(3);
    distance := 0;
    for side in 1:2 loop
      tip := pos+(2*side-3)*ha;
      outside := 0;
      isolated := 0;
      for j in 1:3 loop
        delta[j] := max(-half[j],min(half[j],tip[j]))-tip[j];
        if abs(tip[j]) > half[j] then
          outside := outside+1;
          isolated := j;
        end if;
      end for;
      square := delta*delta;
      if outside <= 1 and square < best then
        best := square;
        first := 2*side-3;
        face := isolated;
      end if;
    end for;
    for vertex in 0:7 loop
      signs := cornerSigns(vertex);
      for j in 1:3 loop
        if signs[j] < 0 then
          (square,segment,along,bound) := edge(pos,ha,halfLength,half,signs,j);
          if square < best-1e-15 then
            best := square;
            first := segment;
            distance := along;
            corner := signs;
            selected := j;
            clipped := bound;
            if bound > 0 then
              corner[j] := 1;
            end if;
          end if;
        end if;
      end for;
    end for;
    shift := -4;
    if selected > 0 then
      opposite := {(ha[i] > 0) <> (corner[i] > 0) for i in 1:3};
      shift := if clipped == 0 then edgeOffset(axis,ha,half,first,distance,selected,opposite)
        else cornerOffset(axis,ha,half,first,opposite);
    elseif face > 0 then
      shift := faceOffset(pos,ha,half,first,face);
    end if;
    parameters := {first,if shift > -3 then first+shift else -4.0};
  end segments;

  function placement "World center, three rotated axes, then half extents"
    input Real box[10];
    output Real frame[15];
  protected
    Real R[3,3];
  algorithm
    R := rotation(box[4:7]);
    frame := cat(1,box[1:3],R[:,1],R[:,2],R[:,3],box[8:10]);
  end placement;

  function capsuleSurfaces "Two candidate points, normals and gaps. An unavailable slot has zero gap"
    input Real capsule[8], frame[15];
    output Real points[14];
  protected
    Real R[3,3], pos[3], axis[3], shaft[3], u[2], center[3];
  algorithm
    points := zeros(14);
    R := transpose({frame[4:6],frame[7:9],frame[10:12]});
    pos := (capsule[1:3]-frame[1:3])*R;
    axis := capsule[4:6]*R;
    shaft := axis*capsule[7];
    u := if capsule[7] == 0 then {0.0,-4.0} else segments(pos,axis,capsule[7],frame[13:15]);
    for i in 1:2 loop
      if u[i] > -3 then
        center := if capsule[7] == 0 then capsule[1:3] else frame[1:3]+R*(pos+u[i]*shaft);
        points[7*i-6:7*i] := sphereSurface(center,capsule[8],frame[1:3],frame[13:15],R);
      end if;
    end for;
  end capsuleSurfaces;

  function capsulePoints "Two witness rows, each ending with the one-based active slot or zero"
    input Real capsule[8] "World center, unit shaft, half length, radius";
    input Real box[10];
    output Real result[28];
  protected
    Real points[14], surface[7], basis[3,3];
  algorithm
    result := zeros(28);
    points := capsuleSurfaces(capsule,placement(box));
    for i in 1:2 loop
      surface := points[7*i-6:7*i];
      if surface[7]<0 then
        basis := M.frame(surface[4:6]);
        result[14*i-13:14*i] := cat(1,surface[1:3],basis[1,:],basis[2,:],basis[3,:],{surface[7],1.0*i});
      end if;
    end for;
  end capsulePoints;

  function poseDirection "Two rigid poses supply twelve independent world-frame directions"
    input Real capsule[8], frame[15];
    input Integer column "Zero-based translation and rotation components, capsule first";
    output Real direction[23] "Tangents of capsule and frame, with sizes held constant";
  protected
    Real axis[3];
  algorithm
    direction := zeros(23);
    axis := {if mod(column,3)==i-1 then 1.0 else 0.0 for i in 1:3};
    if column<3 then
      direction[1:3] := axis;
    elseif column<6 then
      direction[4:6] := vectorProduct(axis,capsule[4:6]);
    elseif column<9 then
      direction[9:11] := axis;
    else
      for j in 1:3 loop
        direction[9+3*j:11+3*j] := vectorProduct(axis,frame[1+3*j:3+3*j]);
      end for;
    end if;
  end poseDirection;

  function surfaceSeed "Compose the friction-frame pullback with point, normal and separation"
    input Real geometry[13], seed[13];
    output Real value[7];
  algorithm
    value := cat(1,seed[1:3],Rumoca.MultiBodyLie.CapsuleLoads.frameLoad(geometry[4:12],seed[4:12]),{seed[13]});
  end surfaceSeed;

  function surfaceWork "Virtual work of one contact direction"
    input Real seed[7], direction[7];
    output Real value[1];
  algorithm
    value[1] := fma(seed[7],direction[7],fma(seed[1],direction[1],seed[4]*direction[4]));
    for i in 2:3 loop
      value[1] := value[1]+fma(seed[i],direction[i],seed[i+3]*direction[i+3]);
    end for;
  end surfaceWork;

  function collect "Expand a body-ordered pair table into an active contact prefix"
    input Integer capacity, body[:], table[:,3];
    input Real capsules[size(body,1),9] "World position, axis, half length, shape and bounding radii";
    input Real box[10], radius;
    input Integer boxBody;
    input Boolean regularize = false;
    output Integer count, ids[capacity], owners[capacity,2];
    output Real point[capacity,3], frame[capacity,3,3], gap[capacity];
  protected
    Integer a, b, object, owner[size(body,1)+2], n;
    Real shapes[size(body,1)+2,9], keep[2], points[28], hit[13];
  algorithm
    object := size(body,1)+1;
    owner := cat(1,{0},body,{boxBody});
    shapes := zeros(size(body,1)+2,9);
    shapes[2:object,:] := capsules;
    shapes[object+1,1:3] := box[1:3];
    shapes[object+1,9] := radius;
    count := 0;
    ids := fill(0,capacity);
    owners := fill(0,capacity,2);
    point := zeros(capacity,3);
    frame := zeros(capacity,3,3);
    gap := zeros(capacity);
    for i in 1:size(table,1) loop
      a := table[i,1]+1;
      b := table[i,2]+1;
      keep := H.candidate(cat(1,shapes[a,1:3],{shapes[a,9]}),
        cat(1,shapes[b,1:3],{shapes[b,9]}),a == 1);
      if keep[2] > 0 then
        points := zeros(28);
        n := 2;
        if b <= object then
          points := H.manifold(shapes[a,1:8],shapes[b,1:8],a == 1,regularize);
        elseif a > 1 then
          points := capsulePoints(shapes[a,1:8],box);
        else
          n := 8;
        end if;
        for j in 1:8 loop
          if j > n then
            break;
          end if;
          if n == 8 then
            hit := floorWitness(box,j-1);
          else
            hit := points[14*j-13:14*j-1];
          end if;
          if hit[13] < 0 then
            count := count+1;
            assert(count <= capacity, "Contact capacity exceeded");
            ids[count] := i;
            owners[count,:] := {owner[a],owner[b]};
            point[count,:] := hit[1:3];
            for k in 1:3 loop
              frame[count,k,:] := hit[3*k+1:3*k+3];
            end for;
            gap[count] := hit[13];
          end if;
        end for;
      end if;
    end for;
  end collect;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.MultiBodyLie.BoxManifold.floorWitness\">floorWitness</a>
to track a particular box corner relative to the horizontal plane z = 0. A positive
gap means the corner is above the floor. Keeping these separated corners lets a caller
follow a slot across the onset of contact.</p>
<p>For a patch between two boxes, see
<a href=\"modelica://Rumoca.Collision.BoxManifold\">BoxManifold</a>.</p>
</html>"));
end BoxManifold;
