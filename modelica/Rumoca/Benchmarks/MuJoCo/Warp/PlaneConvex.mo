// SPDX-License-Identifier: Apache-2.0
// Adapted from MuJoCo Warp 3.8.1 collision_primitive.py, plane_convex (graph path).
// Copyright 2025 The Newton Developers
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Benchmarks.MuJoCo.Warp;
package PlaneConvex "Plane contact with a convex mesh in the pinned Pollen deployment"
  import Rumoca.MathUtilities.fusedMultiplyAdd;
  import Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry.crossProduct;

  function dot3
    input Real x[3], y[3];
    output Real z;
  algorithm
    z := fusedMultiplyAdd(x[3],y[3],fusedMultiplyAdd(x[1],y[1],x[2]*y[2]));
  end dot3;

  function score "Rank by depth, distance, projected area or sum of projected areas"
    input Integer pass;
    input Real depth, threshold, point[3], a[3], b[3], ab[3], ac[3], bc[3];
    output Real value;
  protected
    Real penalty;
  algorithm
    penalty := if depth > threshold then 0 else -1e6;
    if pass == 0 then
      value := depth;
    elseif pass == 1 then
      value := if depth > threshold then depth else -1e6;
    elseif pass == 2 then
      value := dot3(a-point,a-point) + penalty;
    elseif pass == 3 then
      value := abs(dot3(a-point,ab)) + penalty;
    else
      value := (abs(dot3(a-point,ac)) + penalty) + (abs(dot3(b-point,bc)) + penalty);
    end if;
  end score;

  function supports "Walk the stored adjacency in order, retaining the first maximum on ties"
    input Real vertex[:,3], localPlane[3], normal[3];
    input Integer adjacent[size(vertex,1),:] "One-based local indices with zero padding";
    output Integer indices[4];
  protected
    Real a[3], b[3], c[3], ab[3], ac[3], bc[3], depth, best, candidate, threshold;
    Integer current, previous, other;
  algorithm
    current := 1;
    threshold := 0;
    indices := fill(1,4);
    a := zeros(3);
    b := zeros(3);
    ab := zeros(3);
    ac := zeros(3);
    bc := zeros(3);
    for pass in 0:4 loop
      best := -1e6;
      // Each move improves the score strictly. The initial vertex may be revisited once.
      for step in 1:size(vertex,1)+1 loop
        previous := current;
        for edge in 1:size(adjacent,2) loop
          other := adjacent[previous,edge];
          if other == 0 then
            break;
          end if;
          depth := dot3(localPlane-vertex[other,:],normal);
          candidate := score(pass,depth,threshold,vertex[other,:],a,b,ab,ac,bc);
          if candidate > best then
            best := candidate;
            current := other;
          end if;
        end for;
        if current == previous then
          break;
        end if;
      end for;
      if pass == 0 then
        threshold := max(0,best-1e-3);
      else
        indices[pass] := current;
        if pass == 1 then
          a := vertex[current,:];
        elseif pass == 2 then
          b := vertex[current,:];
          ab := crossProduct(normal,a-b);
        elseif pass == 3 then
          c := vertex[current,:];
          ac := crossProduct(normal,a-c);
          bc := crossProduct(normal,b-c);
        end if;
      end if;
    end for;
  end supports;

  function horizontal "Zero-gap horizontal plane at z=0 with normal +z"
    input Real origin[3], rotation[3,3], vertex[:,3];
    input Integer adjacent[size(vertex,1),:];
    output Real contacts[4,14] "Distance, midpoint, collision ID and the fixed plane frame";
  protected
    Real localPlane[3], normal[3], point[3], distance;
    Integer selected[4], slot, id;
    Boolean unique;
  algorithm
    normal := rotation[3,:];
    for k in 1:3 loop
      localPlane[k] := dot3(rotation[:,k],-origin);
    end for;
    selected := supports(vertex,localPlane,normal,adjacent);
    contacts := zeros(4,14);
    contacts[:,5] := fill(-1,4);
    slot := 0;
    id := 0;
    for i in 4:-1:1 loop
      unique := true;
      for j in 1:i-1 loop
        if selected[j] == selected[i] then
          unique := false;
        end if;
      end for;
      if unique then
        point := vertex[selected[i],:];
        distance := -dot3(localPlane-point,normal);
        if distance < 0 then
          slot := slot + 1;
          contacts[slot,1] := distance;
          for k in 1:3 loop
            contacts[slot,1+k] := origin[k] + dot3(rotation[k,:],point);
          end for;
          contacts[slot,4] := fusedMultiplyAdd(-0.5,distance,contacts[slot,4]);
          contacts[slot,5] := id;
          contacts[slot,6:14] := {0,0,1, 0,1,0, -1,0,0};
        end if;
        id := id + 1;
      end if;
    end for;
  end horizontal;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Warp.PlaneConvex.horizontal\">horizontal</a>
checks a convex shape against the plane z = 0 with upward normal. It returns up to
four contacts at strictly negative distances from the plane.</p>
<p>Read column 5 first. A collision identifier of −1 marks an unused row, while zero is a
valid identifier. Column 1 gives signed distance and columns 2 through 4 the midpoint.</p>
</html>"));
end PlaneConvex;
