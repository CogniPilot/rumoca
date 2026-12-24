// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model LayeredTrianglePixel "Box-filtered pixel with two projected opaque triangles"
  input Real front[3,2] "First triangle in image-plane coordinates, either winding";
  input Real rear[3,2] "Second triangle in image-plane coordinates, either winding";
  input Real frontColor[3], rearColor[3], background[3] "Constant linear RGB for each layer";
  input Real pixel[2] "Pixel centre in image-plane coordinates";
  input Real width(min=1e-9)=1, height(min=1e-9)=1 "Pixel footprint dimensions";
  input Real frontProximity[3]={1,0,0} "First triangle's proximity at the pixel centre and its u and v slopes";
  input Real rearProximity[3]={0,0,0} "Second triangle's proximity at the pixel centre and its u and v slopes";
  output Real frontCoverage "Visible fraction of the pixel covered by the first triangle";
  output Real rearCoverage "Visible fraction of the pixel covered by the second triangle";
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
          else if rate > 0 or position > 0 then upper
          else if position < 0 or (j < i and clipEdge*edge > 0) then min(upper,0)
          else upper;
      end for;
      // The directed segment contributes to the shoelace sum without sorting the vertices.
      area := area+max(0,upper-lower)*cross2(origin,edge)/2;
    end for;
    area := max(0,area);
  end clippedArea;

  function frontOverlapArea "Clip the overlap where the first triangle is nearer"
    input Real edges[:,4] "Counterclockwise edges of the overlap boundaries";
    input Real difference[3] "First minus second proximity in pixel-local coordinates";
    input Real width, height;
    input Real overlap;
    output Real area;
  protected
    Real span, scale;
    Real normal[2], centre[2], tangent[2];
  algorithm
    span := (abs(difference[2])*width+abs(difference[3])*height)/2;
    if difference[1] >= span then
      area := overlap;
    else
      if difference[1] <= -span then
        area := 0;
      else
        // Inside this branch the depth boundary intersects the pixel and has a nonzero normal.
        scale := max(abs(difference[2]),abs(difference[3]));
        normal := difference[2:3]/scale;
        centre := -(difference[1]/scale)/(normal*normal)*normal;
        tangent := (width+height)*{normal[2],-normal[1]};
        area := clippedArea(cat(1,edges,[centre[1]-tangent[1],centre[2]-tangent[2],
          2*tangent[1],2*tangent[2]]));
      end if;
    end if;
  end frontOverlapArea;

  function evaluatePixel "Compute coverage and color in one evaluation"
    input Real front[3,2], rear[3,2], frontColor[3], rearColor[3], background[3];
    input Real pixel[2], width, height, frontProximity[3], rearProximity[3];
    output Real frontCoverage, rearCoverage, red, green, blue;
  protected
    Real frontLocal[3,2], rearLocal[3,2], footprint[4,4], frontEdges[3,4], rearEdges[3,4];
    Real frontWinding, rearWinding, frontArea, rearArea, overlap, frontOverlap;
  algorithm
    for i in 1:3 loop
      frontLocal[i,:] := front[i,:]-pixel;
      rearLocal[i,:] := rear[i,:]-pixel;
    end for;
    footprint := [-width/2,-height/2,width,0;
                   width/2,-height/2,0,height;
                   width/2, height/2,-width,0;
                  -width/2, height/2,0,-height];
    frontWinding := cross2(frontLocal[2,:]-frontLocal[1,:],frontLocal[3,:]-frontLocal[1,:]);
    rearWinding := cross2(rearLocal[2,:]-rearLocal[1,:],rearLocal[3,:]-rearLocal[1,:]);
    frontEdges := triangleBoundary(frontLocal,frontWinding);
    rearEdges := triangleBoundary(rearLocal,rearWinding);
    frontArea := if abs(frontWinding) > 0 then clippedArea(cat(1,footprint,frontEdges)) else 0;
    rearArea := if abs(rearWinding) > 0 then clippedArea(cat(1,footprint,rearEdges)) else 0;
    overlap := if abs(frontWinding) > 0 and abs(rearWinding) > 0 then
      clippedArea(cat(1,footprint,frontEdges,rearEdges)) else 0;
    frontOverlap := if overlap > 0 then frontOverlapArea(cat(1,footprint,frontEdges,rearEdges),
      frontProximity-rearProximity,width,height,overlap) else 0;
    frontCoverage := (frontArea-overlap+frontOverlap)/(width*height);
    rearCoverage := (rearArea-frontOverlap)/(width*height);
    red := background[1]+frontCoverage*(frontColor[1]-background[1])+rearCoverage*(rearColor[1]-background[1]);
    green := background[2]+frontCoverage*(frontColor[2]-background[2])+rearCoverage*(rearColor[2]-background[2]);
    blue := background[3]+frontCoverage*(frontColor[3]-background[3])+rearCoverage*(rearColor[3]-background[3]);
  end evaluatePixel;

  Real red, green, blue;
equation
  (frontCoverage, rearCoverage, red, green, blue) = evaluatePixel(front, rear, frontColor, rearColor,
    background, pixel, width, height, frontProximity, rearProximity);
  rgb[1] = red;
  rgb[2] = green;
  rgb[3] = blue;
  annotation(Documentation(info="<html>
<p>Integrates two projected opaque triangles over a rectangular pixel.
The proximity fields are linear in image-plane coordinates relative to the
pixel centre. Higher proximity is nearer, with ties assigned to the first
triangle. Supply negative depth for orthographic projection or reciprocal
positive camera depth for perspective projection after near-plane clipping.
The overlap is split along the line of equal proximity and each layer keeps
its nearest portion. The defaults put the first triangle entirely in front.</p>
<p>Within a fixed clipping topology the area depends smoothly on the
vertices. At coincident edges and changes of clipping topology, the
one-sided derivatives can differ. Vertices and dimensions are expressed
in the same image space as the pixel.</p>
</html>"));
end LayeredTrianglePixel;
