// SPDX-License-Identifier: Apache-2.0
// Grid culling and prism construction adapted to Modelica from MuJoCo 3.11.0, engine_collision_convex.c.
// Copyright 2021 DeepMind Technologies Limited
within Rumoca.Collision;
package HeightField "Contact between a convex hull and a finite triangulated heightfield"
  function contacts "Evaluate only the heightfield prisms in the hull's local bounds"
    input Real vertices[:, 3] "Convex hull vertices resolved in the heightfield frame";
    input Real center[3] "Center of the hull in that frame";
    input Real height[:, :] "Normalized terrain elevations; rows advance along y, columns along x";
    input Real halfExtent[2] "Half width and half length of the terrain";
    input Real elevation "Height in metres represented by a unit elevation sample";
    input Real baseDepth "Distance from zero to the bottom of each prism";
    input Integer capacity = 50 "Maximum returned contacts";
    output Real point[capacity, 3] "Contact midpoints in the heightfield frame";
    output Real normal[capacity, 3] "Normals from the heightfield toward the hull";
    output Real gap[capacity];
    output Integer count;
    output Boolean converged "True if every tested convex query converged and capacity was sufficient";
  protected
    Integer rows = size(height, 1);
    Integer columns = size(height, 2);
    Real lower[3];
    Real upper[3];
    Real cell[2];
    Integer firstRow;
    Integer lastRow;
    Integer firstColumn;
    Integer lastColumn;
    Integer columnCount;
    Integer prismCount;
    Integer cellIndex;
    Integer triangle;
    Integer r;
    Integer c;
    Real top[3, 3];
    Real prism[6, 3];
    Real prismCenter[3];
    Real distance;
    Real pointA[3];
    Real pointB[3];
    Real axis[3];
    Boolean valid;
  algorithm
    assert(size(vertices, 1) > 0 and rows >= 2 and columns >= 2 and min(halfExtent) > 0 and
      elevation >= 0 and baseDepth > 0 and capacity > 0, "Invalid convex heightfield dimensions");
    point := zeros(capacity, 3);
    normal := zeros(capacity, 3);
    gap := zeros(capacity);
    count := 0;
    converged := true;
    lower := vertices[1,:];
    upper := vertices[1,:];
    for i in 2:size(vertices, 1) loop
      for axisIndex in 1:3 loop
        lower[axisIndex] := min(lower[axisIndex], vertices[i,axisIndex]);
        upper[axisIndex] := max(upper[axisIndex], vertices[i,axisIndex]);
      end for;
    end for;
    if not Rumoca.Collision.aabbOverlap(lower, upper,
      {-halfExtent[1], -halfExtent[2], -baseDepth}, {halfExtent[1], halfExtent[2], elevation}) then
      return;
    end if;
    cell := {2 * halfExtent[1] / (columns - 1), 2 * halfExtent[2] / (rows - 1)};
    firstColumn := max(1, 1 + integer(floor((lower[1] + halfExtent[1]) / cell[1])));
    lastColumn := min(columns - 1, integer(ceil((upper[1] + halfExtent[1]) / cell[1])));
    firstRow := max(1, 1 + integer(floor((lower[2] + halfExtent[2]) / cell[2])));
    lastRow := min(rows - 1, integer(ceil((upper[2] + halfExtent[2]) / cell[2])));
    columnCount := max(0, lastColumn - firstColumn + 1);
    prismCount := max(0, lastRow - firstRow + 1) * columnCount * 2;
    for i in 1:2 * (rows - 1) * (columns - 1) loop
      if i > prismCount then
        break;
      end if;
      cellIndex := div(i - 1, 2);
      r := firstRow + div(cellIndex, columnCount);
      c := firstColumn + mod(cellIndex, columnCount);
      triangle := mod(i - 1, 2) + 1;
      top := cellTriangle(height, r, c, cell, halfExtent, elevation, triangle);
      distance := 0;
      valid := true;
      pointA := zeros(3);
      pointB := zeros(3);
      axis := zeros(3);
      if max(top[:,3]) >= lower[3] then
        prism := cat(1, {{top[k,1], top[k,2], -baseDepth} for k in 1:3}, top);
        prismCenter := fill(1 / 6, 6) * prism;
        (distance, pointA, pointB, axis, valid) :=
          ConvexPolytope.signedDistance(prism, vertices, prismCenter - center);
      end if;
      if not valid or (distance < 0 and count == capacity) then
        converged := false;
        break;
      end if;
      if distance < 0 then
        count := count + 1;
        point[count,:] := 0.5 * (pointA + pointB);
        normal[count,:] := -axis;
        gap[count] := distance;
      end if;
    end for;
    annotation(Documentation(info="<html>
<p>Follows the finite grid culling and triangle-prism construction used by
<a href='https://github.com/google-deepmind/mujoco/blob/b85fdca54f0e0038b804af146a0b4e94199e00d0/src/engine/engine_collision_convex.c'>MuJoCo 3.11.0 heightfield collision</a>.
The reference shape is the terrain. Its cells are visited in row-major order.
The diagonal connects the lower-left vertex to the upper-right vertex.</p>
</html>"));
  end contacts;

protected
  function cellTriangle
    input Real height[:, :];
    input Integer row;
    input Integer column;
    input Real cell[2];
    input Real halfExtent[2];
    input Real elevation;
    input Integer triangle;
    output Real top[3, 3];
  protected
    Real x;
    Real y;
    Real right;
    Real upper;
  algorithm
    x := cell[1] * (column - 1) - halfExtent[1];
    y := cell[2] * (row - 1) - halfExtent[2];
    right := cell[1] * column - halfExtent[1];
    upper := cell[2] * row - halfExtent[2];
    if triangle == 1 then
      top := {{x, upper, elevation * height[row+1,column]},
        {x, y, elevation * height[row,column]},
        {right, upper, elevation * height[row+1,column+1]}};
    else
      top := {{x, y, elevation * height[row,column]},
        {right, upper, elevation * height[row+1,column+1]},
        {right, y, elevation * height[row,column+1]}};
    end if;
  end cellTriangle;
end HeightField;
