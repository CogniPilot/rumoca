// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model LayeredTrianglePixel "Box-filtered orthographic pixel with two opaque, depth-ordered triangles"
  input Real front[3,2] "Nearer triangle in image-plane coordinates, either winding";
  input Real rear[3,2] "Farther triangle in image-plane coordinates, either winding";
  input Real frontColor[3], rearColor[3], background[3] "Constant linear RGB for each layer";
  input Real pixel[2] "Pixel centre in image-plane coordinates";
  input Real width(min=1e-9)=1, height(min=1e-9)=1 "Pixel footprint dimensions";
  output Real frontCoverage "Visible fraction of the pixel covered by the nearer triangle";
  output Real rearCoverage "Visible fraction of the pixel covered by the farther triangle";
  output Real rgb[3] "Box-filtered linear RGB";
protected
  function cross2 "Signed area of the parallelogram spanned by two image-plane vectors"
    input Real a[2], b[2];
    output Real area;
  algorithm
    area := a[1]*b[2]-a[2]*b[1];
  end cross2;

  function triangleBoundary "Counterclockwise boundary segments of a projected triangle"
    input Real triangle[3,2];
    input Real winding "Signed doubled triangle area";
    output Real edges[3,4];
  protected
    Integer nextVertex;
  algorithm
    edges := zeros(3,4);
    for i in 1:3 loop
      nextVertex := mod(i,3)+1;
      edges[i,1:2] := if winding < 0 then triangle[nextVertex,:] else triangle[i,:];
      edges[i,3:4] := if winding < 0 then triangle[i,:]-triangle[nextVertex,:]
        else triangle[nextVertex,:]-triangle[i,:];
    end for;
  end triangleBoundary;

  function clippedArea "Area of the intersection of convex polygons"
    input Real edges[:,4] "Counterclockwise segments {start u, start v, delta u, delta v}";
    output Real area;
  protected
    Real origin[2], edge[2], clipEdge[2], position, rate, lower, upper;
  algorithm
    origin := zeros(2);
    edge := zeros(2);
    clipEdge := zeros(2);
    position := 0;
    rate := 0;
    lower := 0;
    upper := 0;
    area := 0;
    for i in 1:size(edges,1) loop
      origin := edges[i,1:2];
      edge := edges[i,3:4];
      lower := 0;
      upper := 1;
      for j in 1:size(edges,1) loop
        clipEdge := edges[j,3:4];
        position := cross2(clipEdge,origin-edges[j,1:2]);
        rate := cross2(clipEdge,edge);
        // For a point at parameter s the retained half-plane is position+s*rate >= 0.
        lower := if rate > 0 then max(lower,-position/rate) else lower;
        // Count a shared, equally oriented boundary only at its first occurrence.
        upper := if rate < 0 then min(upper,-position/rate)
          elseif rate > 0 or position > 0 then upper
          elseif position < 0 or (j < i and clipEdge*edge > 0) then min(upper,0)
          else upper;
      end for;
      // The directed segment contributes to the shoelace sum without sorting the vertices.
      area := area+max(0,upper-lower)*cross2(origin,edge)/2;
    end for;
    area := max(0,area);
  end clippedArea;

  Real frontLocal[3,2], rearLocal[3,2], footprint[4,4], frontEdges[3,4], rearEdges[3,4];
  Real frontWinding, rearWinding, overlap;
equation
  for i in 1:3 loop
    frontLocal[i,:] = front[i,:]-pixel;
    rearLocal[i,:] = rear[i,:]-pixel;
  end for;
  footprint = [-width/2,-height/2,width,0;
                width/2,-height/2,0,height;
                width/2, height/2,-width,0;
               -width/2, height/2,0,-height];
  frontWinding = cross2(frontLocal[2,:]-frontLocal[1,:],frontLocal[3,:]-frontLocal[1,:]);
  rearWinding = cross2(rearLocal[2,:]-rearLocal[1,:],rearLocal[3,:]-rearLocal[1,:]);
  frontEdges = triangleBoundary(frontLocal,frontWinding);
  rearEdges = triangleBoundary(rearLocal,rearWinding);
  frontCoverage = noEvent(if abs(frontWinding) > 0 then
    clippedArea(cat(1,footprint,frontEdges))/(width*height) else 0);
  overlap = noEvent(if abs(frontWinding) > 0 and abs(rearWinding) > 0 then
    clippedArea(cat(1,footprint,frontEdges,rearEdges))/(width*height) else 0);
  rearCoverage = noEvent(if abs(rearWinding) > 0 then
    clippedArea(cat(1,footprint,rearEdges))/(width*height)-overlap else 0);
  rgb = background+frontCoverage*(frontColor-background)+rearCoverage*(rearColor-background);
  annotation(Documentation(info="<html>
<p>Integrates two projected opaque triangles over a rectangular pixel.
The front triangle lies in front over the entire region of overlap.
Clip each triangle to the pixel, then subtract the portion of the rear
triangle inside the front triangle. This gives the visible coverage of
each layer even if their edges cross inside the pixel.</p>
<p>Within a fixed clipping topology the area depends smoothly on the
vertices. At coincident edges and changes of clipping topology, the
one-sided derivatives can differ. Vertices and dimensions are expressed
in the same image space as the pixel.</p>
</html>"));
end LayeredTrianglePixel;
