within Rumoca.Rendering;
package RayCoverage "Visible triangle selection and primary sampling for the ray view"

  model Grid "Physical pixel steps in normalized device coordinates and tile grid dimensions"
    input Real width,height;
    output Real tile,columns,rows,stepX,stepY;
  equation
    tile = 8;
    columns = -noEvent(floor(-width/tile));
    rows = -noEvent(floor(-height/tile));
    stepX = 2/max(1,width);
    stepY = 2/max(1,height);
  end Grid;

  model Segment "Clip a homogeneous line to the camera near plane before perspective division"
    input Real ax,ay,aw,bx,by,bw,nearDistance;
    output Real x0,y0,x1,y1 "Normalized bounds, inverted horizontally if wholly behind the plane";
  protected
    Real cutA,cutB,leftX,leftY,rightX,rightY;
  equation
    cutA = noEvent(if aw < nearDistance and bw >= nearDistance then (nearDistance-aw)/(bw-aw) else 0);
    cutB = noEvent(if bw < nearDistance and aw >= nearDistance then (nearDistance-bw)/(aw-bw) else 0);
    leftX = (ax+cutA*(bx-ax))/max(nearDistance,aw);
    leftY = (ay+cutA*(by-ay))/max(nearDistance,aw);
    rightX = (bx+cutB*(ax-bx))/max(nearDistance,bw);
    rightY = (by+cutB*(ay-by))/max(nearDistance,bw);
    x0 = noEvent(if max(aw,bw) < nearDistance then 1 else min(leftX,rightX));
    x1 = noEvent(if max(aw,bw) < nearDistance then -1 else max(leftX,rightX));
    y0 = min(leftY,rightY);
    y1 = max(leftY,rightY);
  end Segment;

  model Span "Clamped half-open tile rectangle, measured from the upper left"
    input Real x0,y0,x1,y1 "Normalized device bounds";
    input Real path "A two-pixel path margin includes its far boundary. Panels need one pixel.";
    input Real width,height,tile,columns,rows;
    output Real left,top,right,bottom;
  protected
    Real margin,lastX,lastY;
  equation
    margin = noEvent(if path > 0 then 2 else 1);
    left = max(0,min(columns,noEvent(floor(((1+x0)*width/2-margin)/tile))));
    top = max(0,min(rows,noEvent(floor(((1-y1)*height/2-margin)/tile))));
    lastX = ((1+x1)*width/2+margin)/tile;
    lastY = ((1-y0)*height/2+margin)/tile;
    right = max(0,min(columns,noEvent(if x0 > x1 then 0 else if path > 0 then floor(lastX)+1 else -floor(-lastX))));
    bottom = max(0,min(rows,noEvent(if y0 > y1 then 0 else if path > 0 then floor(lastY)+1 else -floor(-lastY))));
  end Span;

  model Selection "Prioritize vehicles, repeated scenery, silhouettes and fine details in that order"
    input Real vehicle,detail,instanced,copies,fixedPlacement,first,length,vertices,deformed;
    input Real x,y,z,eyeX,eyeY,eyeZ;
    output Real priority,distanceSquared,last,minimumFaces,mayShare,rigid;
  protected
    Real repeated;
  equation
    last = min(vertices,first+length);
    minimumFaces = 32;
    repeated = noEvent(if instanced > 0 and copies > 1 and fixedPlacement > 0 then 1 else 0);
    mayShare = noEvent(if instanced > 0 and copies > 0 and (vehicle > 0 or repeated > 0) then 1 else 0);
    rigid = noEvent(if vehicle > 0 and instanced <= 0 and deformed <= 0 then 1 else 0);
    priority = noEvent(if vehicle > 0 then 3 else if detail <= 0 then 1
      else if repeated > 0 and last-first >= 3*minimumFaces then 2 else 0);
    distanceSquared = (x-eyeX)^2 + (y-eyeY)^2 + (z-eyeZ)^2;
  end Selection;

  model Admission "Intersect a material group with the draw range and the remaining triangle budgets"
    input Real vehicle,first,last,groupFirst,groupLength,opacity;
    input Real copies,minimumFaces,mayShare,remaining,sceneryRemaining;
    output Real start,finish,shared,included;
  protected
    Real faces,budget;
  equation
    budget = noEvent(if vehicle > 0 then remaining else min(remaining,sceneryRemaining));
    start = max(first,groupFirst);
    faces = max(0,noEvent(floor((min(last,groupFirst+groupLength)-start)/3)));
    finish = start+3*faces;
    shared = noEvent(if mayShare > 0 and faces >= minimumFaces and faces <= budget then 1 else 0);
    included = noEvent(if opacity < 0.005 then 0 else min(budget,if shared > 0 then faces else faces*copies));
  end Admission;

  model Finish "Choose alpha handling and decide which fields can carry smooth normals"
    input Real layer,alphaTest,transparent,opacity,sand,unlit,expanded,hasNormal;
    output Real alphaCutoff,blendOpacity,smoothNormal;
  equation
    alphaCutoff = max(alphaTest,noEvent(if transparent > 0 and abs(layer) > 0 then 0.005 else 0));
    blendOpacity = noEvent(if transparent > 0 then opacity else -1);
    smoothNormal = noEvent(if expanded <= 0 and hasNormal > 0 and sand <= 0 and unlit >= 0 then 1 else 0);
  end Finish;

  model NormalCode "Inverse of RayMaterial.RayNormal, with zero reserved for a missing normal"
    input Real x,y,z;
    output Real code;
  protected
    Real sizeL1,denominator,u,v;
  equation
    sizeL1 = abs(x)+abs(y)+abs(z);
    denominator = noEvent(if sizeL1 > 0 then sizeL1 else 1);
    u = noEvent(if z >= 0 then x/denominator else (if x < 0 then -1 else 1)*(1-abs(y)/denominator));
    v = noEvent(if z >= 0 then y/denominator else (if y < 0 then -1 else 1)*(1-abs(x)/denominator));
    code = noEvent(if sizeL1 > 0 then 1+floor((u+1)*2047.5+0.5)+4096*floor((v+1)*2047.5+0.5) else 0);
  end NormalCode;
  annotation(Documentation(info="<html>
<p><code>Grid</code> divides the image into 8 by 8 pixel tiles, rounding partial tiles up.
Clip segments at the near plane before dividing by depth. Reversed horizontal bounds indicate
a segment entirely behind that plane.</p>
</html>"));
end RayCoverage;
