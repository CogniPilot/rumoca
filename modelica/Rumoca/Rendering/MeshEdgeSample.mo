// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model MeshEdgeSample "Reference orthographic visibility derivative across one projected mesh edge"
  parameter Integer nTriangles(min=1)=1;
  parameter Integer edgeTriangle(min=1,max=nTriangles)=1;
  parameter Integer vertexA(min=1,max=3)=1;
  parameter Integer vertexB(min=1,max=3)=2;
  parameter Real probeDistance(min=1e-9)=1e-5 "Offset from the projected edge in camera-plane units";
  input Real vertices[nTriangles,3,3] "Triangle vertices in camera u, v, depth coordinates";
  input Real colors[nTriangles,3] "Linear RGB evaluated on each triangle";
  input Real background[3] "Linear RGB behind the geometry";
  input Real pixel[2] "Pixel centre in camera-plane units";
  input Real width(min=1e-9)=1, height(min=1e-9)=1 "Pixel footprint in camera-plane units";
  output Real rgb[3] "Box-filtered pixel for a complete, isolated edge crossing";
  output Real dRgbOffset[3] "Derivative per unit of normal edge translation at fixed orientation";
  output Real normal[2] "Image-plane normal determining positive offset";
  output Boolean completeCrossing "The selected segment spans the footprint without an endpoint inside it";
protected
  Real first[2], segment[2], tangent[2], anchor[2], samples[2,2];
  Real halfSize[2], axisDirection[2], chordLow[2], chordHigh[2], midpoint[2], probeLimit[2];
  Real length, along, halfAlong, halfAcross, offset, chordStart, chordEnd, probe;
  Real depth[2,nTriangles+1], visible[2,nTriangles+1,3];
  RayTriangle queries[2*nTriangles](each oz=0,each dx=0,each dy=0,each dz=1,
    each sunX=0,each sunY=0,each sunZ=1);
  VisibilityEdge filter(width=width,height=height);
equation
  first = vertices[edgeTriangle,vertexA,1:2];
  segment = vertices[edgeTriangle,vertexB,1:2]-first;
  length = sqrt(segment*segment);
  tangent = noEvent(if length > 1e-12 then segment/length else {1,0});
  normal = {-tangent[2],tangent[1]};
  along = (pixel-first)*tangent;
  offset = (first-pixel)*normal;
  anchor = offset*normal; // Closest point on the line in pixel-centred coordinates.
  halfSize = {width/2,height/2};
  halfAlong = abs(tangent[1])*halfSize[1]+abs(tangent[2])*halfSize[2];
  halfAcross = abs(normal[1])*halfSize[1]+abs(normal[2])*halfSize[2];
  for axis in 1:2 loop
    axisDirection[axis] = noEvent(if tangent[axis] < 0 then -1 else 1);
    chordLow[axis] = noEvent(if abs(tangent[axis]) > 0 then
      (-halfSize[axis]-axisDirection[axis]*anchor[axis])/abs(tangent[axis]) else -halfAlong);
    chordHigh[axis] = noEvent(if abs(tangent[axis]) > 0 then
      (halfSize[axis]-axisDirection[axis]*anchor[axis])/abs(tangent[axis]) else halfAlong);
    probeLimit[axis] = noEvent(if abs(normal[axis]) > 0 then
      max(0,halfSize[axis]-abs(midpoint[axis]))/(2*abs(normal[axis])) else probeDistance);
  end for;
  chordStart = max(chordLow[1],chordLow[2]);
  chordEnd = min(chordHigh[1],chordHigh[2]);
  completeCrossing = length > 1e-12 and abs(offset) < halfAcross
    and chordStart < chordEnd and along+chordStart >= 0 and along+chordEnd <= length;
  midpoint = anchor+((chordStart+chordEnd)/2)*tangent;
  probe = min(probeDistance,min(probeLimit[1],probeLimit[2]));
  samples[1,:] = pixel+midpoint-probe*normal;
  samples[2,:] = pixel+midpoint+probe*normal;
  for side in 1:2 loop
    depth[side,1] = 1e10;
    visible[side,1,:] = background;
    for face in 1:nTriangles loop
      queries[(side-1)*nTriangles+face].ox = samples[side,1];
      queries[(side-1)*nTriangles+face].oy = samples[side,2];
      queries[(side-1)*nTriangles+face].ax = vertices[face,1,1];
      queries[(side-1)*nTriangles+face].ay = vertices[face,1,2];
      queries[(side-1)*nTriangles+face].az = vertices[face,1,3];
      queries[(side-1)*nTriangles+face].bx = vertices[face,2,1];
      queries[(side-1)*nTriangles+face].by = vertices[face,2,2];
      queries[(side-1)*nTriangles+face].bz = vertices[face,2,3];
      queries[(side-1)*nTriangles+face].cx = vertices[face,3,1];
      queries[(side-1)*nTriangles+face].cy = vertices[face,3,2];
      queries[(side-1)*nTriangles+face].cz = vertices[face,3,3];
      depth[side,face+1] = min(depth[side,face],queries[(side-1)*nTriangles+face].distance);
      visible[side,face+1,:] = noEvent(if depth[side,face+1] < depth[side,face]
        then colors[face,:] else visible[side,face,:]);
    end for;
  end for;
  filter.normalX = normal[1];
  filter.normalY = normal[2];
  filter.offset = offset;
  filter.low = visible[1,nTriangles+1,:];
  filter.high = visible[2,nTriangles+1,:];
  rgb = noEvent(if completeCrossing then filter.rgb else background);
  dRgbOffset = noEvent(if completeCrossing then filter.dRgbOffset else zeros(3));
  annotation(Documentation(info="<html>
<p>Supply one candidate triangle edge across an orthographic pixel, with
constant visible radiance on either side. Clip the projected line to the
pixel and sample the nearest surfaces on either side of the chord
midpoint. Another triangle can hide the candidate edge and remove its
derivative contribution. The flag checks that the finite segment spans
the footprint. Pixels crossed by additional boundaries
or an edge endpoint require a more general coverage calculation.</p>
</html>"));
end MeshEdgeSample;
