// SPDX-License-Identifier: Apache-2.0
within Rumoca.Meshing;
function triangleBoxBands "Centre intervals for intersection of a triangle with a translated axis-aligned box"
  input Real vertices[3,3] "Three corner positions in a common Cartesian frame";
  input Real halfExtent[3] "Box half-widths in the same coordinates";
  output Real bands[10,5] "Each row contains a separating axis and the inclusive centre projection limits";
protected
  Real edges[3,3],basis[3,3]=identity(3),direction[3],projection[3],radius;
algorithm
  for i in 1:3 loop
    edges[i,:]:=vertices[mod(i,3)+1,:]-vertices[i,:];
  end for;
  for q in 1:10 loop
    if q==1 then
      direction:=cross(edges[1,:],edges[2,:]);
    else
      direction:=cross(edges[1+div(q-2,3),:],basis[1+mod(q-2,3),:]);
    end if;
    projection:=vertices*direction;
    radius:=abs(direction)*halfExtent;
    bands[q,:]:={direction[1],direction[2],direction[3],min(projection)-radius,max(projection)+radius};
  end for;
  annotation(Documentation(info="<html><p>First restrict candidate centres using the triangle bounds expanded by the box half-widths along X, Y and Z. The separating-axis triangle test follows Akenine-Möller (2001), <a href=\"https://doi.org/10.1080/10867651.2001.10487535\">Fast 3D Triangle-Box Overlap Testing</a>. The remaining ten axes are the triangle normal and the cross products of its three edges with the Cartesian axes. A centre intersects when its projection lies in every interval. A zero axis imposes no constraint. Coordinates can be scaled per axis before computing the bands.</p></html>"));
end triangleBoxBands;
