// SPDX-License-Identifier: Apache-2.0
// Grid culling and prism construction adapted to Modelica from MuJoCo 3.11.0, engine_collision_convex.c.
// Copyright 2021 DeepMind Technologies Limited
within Rumoca.Collision;
package HeightField "Contact between a convex hull and a finite triangulated heightfield"
  function gridCoordinate "Fractional index in a regular survey with optional coarser margins"
    input Real coordinate(unit="m");
    input Real origin(unit="m") "Coordinate at the start of the fine grid";
    input Real spacing(unit="m") "Signed step along this axis";
    input Real outerSpacing(unit="m");
    input Integer leading "Number of cells before the fine grid";
    input Integer cells "Number of fine cells";
    output Real index;
  protected
    Real distance, clamped;
  algorithm
    distance:=(coordinate-origin)/spacing;
    clamped:=min(cells,max(0,distance));
    index:=leading+clamped+(distance-clamped)*spacing/outerSpacing;
  end gridCoordinate;

  function elevations "Batch terrain elevations on the two triangles of each grid cell, clamped to the survey"
    input Real points[:,3](each unit="m") "Terrain sites in ENU coordinates";
    input Real grid[:,:] "Rows run along north, columns along east";
    input Real origin[2](each unit="m") "First point of the fine grid";
    input Real spacing[2](each unit="m") "Signed steps along east and north";
    input Real scale=1 "Metres per stored grid unit";
    input Real outerSpacing[2]=spacing;
    input Integer leading[2]={0,0};
    input Integer cells[2]={size(grid,2)-1,size(grid,1)-1};
    output Real heights[size(points,1)](each unit="m");
  protected
    Real x,y,u,v,a,b,c,d;
    Integer i,j;
  algorithm
    assert(size(grid,1)>=2 and size(grid,2)>=2,"Terrain sampling needs at least one grid cell");
    for k in 1:size(points,1) loop
      x:=min(size(grid,2)-1,max(0,gridCoordinate(points[k,1],origin[1],spacing[1],outerSpacing[1],leading[1],cells[1])));
      y:=min(size(grid,1)-1,max(0,gridCoordinate(points[k,2],origin[2],spacing[2],outerSpacing[2],leading[2],cells[2])));
      i:=min(size(grid,2)-1,integer(x)+1);
      j:=min(size(grid,1)-1,integer(y)+1);
      u:=x-(i-1);
      v:=y-(j-1);
      a:=grid[j,i];
      b:=grid[j,i+1];
      c:=grid[j+1,i];
      d:=grid[j+1,i+1];
      heights[k]:=scale*(if u+v<=1 then a+u*(b-a)+v*(c-a) else d+(1-u)*(c-d)+(1-v)*(b-d));
    end for;
    annotation(Inline=false,
    Documentation(info="<html>
<p>Each input row gives east, north and up in metres. The first two values locate the
sample. Set <code>scale</code> to metres per stored height unit, for example 0.001 for
millimetres. Provide at least two rows and two columns and nonzero spacing on both
axes.</p>
<p>A grid <code>[0,2;4,8]</code> with origin {0,0} and spacing {1,1} gives 3 m at the
cell centre with unit scale. The diagonal joins the samples 2 and 4. The function
interpolates on triangles and clamps points outside the grid to its edges.</p>
</html>"));
  end elevations;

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
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.Collision.HeightField.elevations\">elevations</a> to
sample a surveyed surface at known horizontal positions. Use
<a href=\"modelica://Rumoca.Collision.HeightField.contacts\">contacts</a> for a convex
hull that can meet the sides of terrain prisms. Both use columns for the first
horizontal coordinate and rows for the second, but the sampling function takes signed
grid spacing while the contact function takes half extents.</p>
</html>"));
end HeightField;
