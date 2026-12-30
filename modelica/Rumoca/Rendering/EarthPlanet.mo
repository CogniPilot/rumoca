within Rumoca.Rendering;
package EarthPlanet "Geodetic projection and radiative transfer on the oblate planet"
  model ShellOffsets "Squared shell radii minus one, evaluated in double precision before upload"
    input Real radius,base,top "Equatorial radius and cloud layer heights in metres";
    output Real atmosphereOffset,cloudBaseOffset,cloudTopOffset;
  equation
    atmosphereOffset = (1+85000/radius)^2-1;
    cloudBaseOffset = (1+base/radius)^2-1;
    cloudTopOffset = (1+top/radius)^2-1;
  end ShellOffsets;

  model ViewRay "Planet-fixed direction through a viewport texel, with either texture orientation"
    input Real u,v,verticalSign,eyeX,eyeY,eyeZ;
    input Real forwardX,forwardY,forwardZ,rightX,rightY,rightZ,upX,upY,upZ;
    input Real sunX,sunY,sunZ;
    output Real rayX,rayY,rayZ,eyeAlong,scatter;
  protected
    Real horizontal,vertical,x,y,z,norm;
  equation
    horizontal = 2*u-1;
    vertical = verticalSign*(2*v-1);
    x = forwardX + horizontal*rightX + vertical*upX;
    y = forwardY + horizontal*rightY + vertical*upY;
    z = forwardZ + horizontal*rightZ + vertical*upZ;
    norm = max(1e-12,sqrt(x*x+y*y+z*z));
    rayX = x/norm;
    rayY = y/norm;
    rayZ = z/norm;
    eyeAlong = eyeX*rayX + eyeY*rayY + eyeZ*rayZ;
    scatter = rayX*sunX + rayY*sunY + rayZ*sunZ;
  end ViewRay;

  model Position "Ray point in equatorial radii"
    input Real eyeX,eyeY,eyeZ,rayX,rayY,rayZ,distance;
    output Real x,y,z;
  equation
    x = eyeX + rayX*distance;
    y = eyeY + rayY*distance;
    z = eyeZ + rayZ*distance;
  end Position;

  model ShellRay "Impact parameter in coordinates scaled by equatorial radius"
    input Real eyeX,eyeY,eyeZ,rayX,rayY,rayZ,polarRatio;
    output Real raySquared,eyeDotRay,impactSquared,displayExponent;
  protected
    Real originZ,directionZ,nx,ny,nz;
  equation
    originZ = eyeZ/polarRatio;
    directionZ = rayZ/polarRatio;
    nx = eyeY*directionZ - originZ*rayY;
    ny = originZ*rayX - eyeX*directionZ;
    nz = eyeX*rayY - eyeY*rayX;
    raySquared = rayX*rayX + rayY*rayY + directionZ*directionZ;
    eyeDotRay = eyeX*rayX + eyeY*rayY + originZ*directionZ;
    impactSquared = (nx*nx + ny*ny + nz*nz)/raySquared;
    displayExponent = 1/2.2;
  end ShellRay;

  model Location "Ellipsoid normal sets both geodetic latitude and solar incidence"
    input Real x,y,z,polarRatio,radius,base,top,sunX,sunY,sunZ;
    output Real u,v,heightM,incidence,fraction,depthM;
  protected
    Real scaledZ,normalZ,norm;
  equation
    scaledZ = z/polarRatio;
    normalZ = scaledZ/polarRatio;
    norm = max(1e-12,sqrt(x*x + y*y + normalZ*normalZ));
    u = 0.5 + atan2(y,x)/6.283185307179586;
    v = 0.5 - asin(min(1,max(-1,normalZ/norm)))/3.141592653589793;
    heightM = max(0,(sqrt(x*x + y*y + scaledZ*scaledZ) - 1)*radius);
    incidence = (x*sunX + y*sunY + normalZ*sunZ)/norm;
    depthM = top - base;
    fraction = min(1,max(0,(heightM - base)/max(1e-6,depthM)));
  end Location;

  model ShellPlan "Adaptive sampling when the projected pixel footprint is known"
    input Real cloudStart,cloudEnd,cloudEnabled,pixelAngle,radius;
    output Real cloudy,clearCells,cloudCells,concentrate;
  protected
    Real footprint,phase;
  equation
    cloudy = noEvent(if cloudEnd > cloudStart and cloudEnabled > 0 then 1 else 0);
    footprint = pixelAngle*cloudStart*radius;
    phase = min(1,max(0,(footprint-50)/270));
    concentrate = noEvent(if pixelAngle > 0 then 1 else 0);
    clearCells = noEvent(if pixelAngle > 0 and cloudy < 0.5 then 12 else 8);
    cloudCells = noEvent(if pixelAngle > 0 then floor(24-17*phase*phase*(3-2*phase)) else 8);
  end ShellPlan;

  model Column "Clip a viewport ray and plan its front-to-back integration"
    input Real u,v,verticalSign,eyeX,eyeY,eyeZ;
    input Real forwardX,forwardY,forwardZ,rightX,rightY,rightZ,upX,upY,upZ;
    input Real sunX,sunY,sunZ,polarRatio,eyeOffset,airOffset,baseOffset,topOffset;
    input Real cloudEnabled,pixelAngle,radius;
    output Real rayX,rayY,rayZ,eyeAlong,scatter,displayExponent,groundDistance;
    output Real startDistance,finishDistance,cloudStart,cloudEnd,bands,clearCells,cloudCells,concentrate;
  protected
    ViewRay view(u=u,v=v,verticalSign=verticalSign,eyeX=eyeX,eyeY=eyeY,eyeZ=eyeZ,
      forwardX=forwardX,forwardY=forwardY,forwardZ=forwardZ,rightX=rightX,rightY=rightY,rightZ=rightZ,
      upX=upX,upY=upY,upZ=upZ,sunX=sunX,sunY=sunY,sunZ=sunZ);
    ShellRay shell(eyeX=eyeX,eyeY=eyeY,eyeZ=eyeZ,rayX=rayX,rayY=rayY,rayZ=rayZ,polarRatio=polarRatio);
    PlanetRay hit(raySquared=shell.raySquared,eyeDotRay=shell.eyeDotRay,impactSquared=shell.impactSquared,
      eyeSquaredOffset=eyeOffset,atmosphereOffset=airOffset,cloudBaseOffset=baseOffset,cloudTopOffset=topOffset);
    ShellPlan plan(cloudStart=cloudStart,cloudEnd=cloudEnd,cloudEnabled=cloudEnabled,
      pixelAngle=pixelAngle,radius=radius);
  equation
    rayX=view.rayX;
    rayY=view.rayY;
    rayZ=view.rayZ;
    eyeAlong=view.eyeAlong;
    scatter=view.scatter;
    displayExponent=shell.displayExponent;
    groundDistance=hit.groundDistance;
    startDistance=hit.atmosphereStart;
    finishDistance=hit.atmosphereEnd;
    cloudStart=hit.cloudStart;
    cloudEnd=hit.cloudEnd;
    bands=noEvent(if finishDistance<=startDistance then 0 elseif plan.cloudy>0 then 3 else 1);
    clearCells=plan.clearCells;
    cloudCells=plan.cloudCells;
    concentrate=plan.concentrate;
  end Column;

  model Band "One clear interval or clear air on each side of a cloud layer"
    input Real index,startDistance,finishDistance,cloudStart,cloudEnd,bands,clearCells,cloudCells,concentrate;
    output Real lower,upper,cells,cloud,focus;
  equation
    lower=noEvent(if index<1 then startDistance elseif index<2 then cloudStart else cloudEnd);
    upper=noEvent(if bands<2 or index>=2 then finishDistance elseif index<1 then cloudStart else cloudEnd);
    cloud=noEvent(if index>=1 and index<2 then 1 else 0);
    cells=noEvent(if upper<=lower then 0 elseif cloud>0 then cloudCells else clearCells);
    focus=noEvent(if cloud>0 then 0 else concentrate);
  end Band;

  model Interval "Midpoint quadrature with optional concentration in the lower atmosphere"
    input Real startRadius,endRadius,index,radius,count,eyeAlong,concentrate;
    output Real distance,lengthM;
  protected
    Real a,b,shift,lower,upper;
  equation
    a = index/count;
    b = (index+1)/count;
    shift = noEvent(if eyeAlong + (startRadius+endRadius)/2 > 0 then -concentrate else concentrate);
    lower = a + shift*a*(1-a);
    upper = b + shift*b*(1-b);
    distance = startRadius + (endRadius-startRadius)*(lower+upper)/2;
    lengthM = (endRadius-startRadius)*(upper-lower)*radius;
  end Interval;

  model Probe "Geodetic coordinates and optical path length at a quadrature point or the ground"
    input Real eyeX,eyeY,eyeZ,rayX,rayY,rayZ,eyeAlong;
    input Real lower,upper,index,cells,focus,polarRatio,radius,base,top,sunX,sunY,sunZ;
    output Real x,y,z,u,v,heightM,incidence,fraction,depthM,lengthM;
  protected
    Interval cell(startRadius=lower,endRadius=upper,index=index,radius=radius,
      count=cells,eyeAlong=eyeAlong,concentrate=focus);
    Position point(eyeX=eyeX,eyeY=eyeY,eyeZ=eyeZ,rayX=rayX,rayY=rayY,rayZ=rayZ,distance=cell.distance);
    Location site(x=x,y=y,z=z,polarRatio=polarRatio,radius=radius,base=base,top=top,sunX=sunX,sunY=sunY,sunZ=sunZ);
  equation
    x=point.x;
    y=point.y;
    z=point.z;
    u=site.u;
    v=site.v;
    heightM=site.heightM;
    incidence=site.incidence;
    fraction=site.fraction;
    depthM=site.depthM;
    lengthM=cell.lengthM;
  end Probe;

  model CloudProfile "Forecast grid registration and local cloud volume filter footprint"
    input Real u,v,width,height,forecast,cloudFraction;
    input Real x,y,z,eyeX,eyeY,eyeZ,originX,originY,originZ;
    input Real eastX,eastY,eastZ,northX,northY,northZ;
    input Real radius,pixelAngle,driftX,driftY;
    output Real mapU,mapV,coverageScale,weight,midWeight,fineWeight;
    output Real coarseX,coarseY,coarseZ,midX,midY,midZ,fineX,fineY,fineZ;
  protected
    Real km,dx,dy,dz,east,north,footprint,rangePhase,pixelPhase,midPhase,finePhase;
  equation
    mapU = noEvent(if forecast > 0 then (u*width+0.5)/width else u);
    mapV = noEvent(if forecast > 0 then (v*(height-1)+0.5)/height else v);
    coverageScale = noEvent(if forecast > 0 then 0.72 else 1);
    km = radius*0.001;
    dx = (x-originX)*km;
    dy = (y-originY)*km;
    dz = (z-originZ)*km;
    east = dx*eastX + dy*eastY + dz*eastZ;
    north = dx*northX + dy*northY + dz*northZ;
    footprint = pixelAngle*sqrt((x-eyeX)^2+(y-eyeY)^2+(z-eyeZ)^2)*km;
    rangePhase = min(1,max(0,(sqrt(east*east+north*north)-12)/108));
    pixelPhase = min(1,max(0,(footprint-0.035)/0.285));
    weight = (1-rangePhase*rangePhase*(3-2*rangePhase))*(1-pixelPhase*pixelPhase*(3-2*pixelPhase));
    midPhase = min(1,max(0,(footprint-0.045)/0.105));
    finePhase = min(1,max(0,(footprint-0.018)/0.057));
    midWeight = 1-midPhase*midPhase*(3-2*midPhase);
    fineWeight = 1-finePhase*finePhase*(3-2*finePhase);
    coarseX = (east-driftX*0.001)*1.52;
    coarseY = (north-driftY*0.001)*1.52;
    coarseZ = 11.83 + cloudFraction*1.65;
    midX = coarseX*2.08+13.2;
    midY = coarseY*2.08+13.2;
    midZ = coarseZ*2.08+13.2;
    fineX = coarseZ*4.14-9.4;
    fineY = coarseX*4.14-9.4;
    fineZ = coarseY*4.14-9.4;
  end CloudProfile;

  model Moisture "Three spatial bands of vapour with optional low-cloud forecast"
    input Real coarse,middle,fine,midWeight,fineWeight,lowCloud;
    output Real moisture;
  protected
    Real midFiltered,fineFiltered;
  equation
    midFiltered = coarse+(middle-coarse)*midWeight;
    fineFiltered = midFiltered+(fine-midFiltered)*fineWeight;
    moisture = 0.54*coarse+0.28*midFiltered+0.18*fineFiltered+
      noEvent(if lowCloud >= 0 then 0.26*(lowCloud-0.5) else 0);
  end Moisture;

  model Transport "Cumulative path radiance and remaining spectral transmission"
    input Real r,g,b,tr,tg,tb,cellR,cellG,cellB,passR,passG,passB;
    output Real red,green,blue,throughRed,throughGreen,throughBlue,opaque;
  equation
    red = r + tr*cellR;
    green = g + tg*cellG;
    blue = b + tb*cellB;
    throughRed = tr*passR;
    throughGreen = tg*passG;
    throughBlue = tb*passB;
    opaque = noEvent(if max(max(throughRed,throughGreen),throughBlue) < 0.005 then 1 else 0);
  end Transport;

  model ColumnStep "Accumulate one illuminated air sample or evaluate the incident ground light"
    input Real heightM,lengthM,radius,incidence,scatter,fraction,moisture,storm,coverage,scale,detail,depthM;
    input Real r,g,b,tr,tg,tb;
    output Real red,green,blue,throughRed,throughGreen,throughBlue,opaque,groundLight;
  protected
    Rumoca.Atmosphere.Earth.PlanetAir air(height_m=heightM,step_m=lengthM,planetRadius_m=radius,
      solarZenithCosine=incidence,scatteringCosine=scatter,cloudHeight=fraction,moisture=moisture,
      storm=storm,satelliteCloud=coverage*scale,detailWeight=detail,cloudThickness_m=depthM);
    Transport accumulated(r=r,g=g,b=b,tr=tr,tg=tg,tb=tb,
      cellR=air.lightRed,cellG=air.lightGreen,cellB=air.lightBlue,
      passR=air.throughRed,passG=air.throughGreen,passB=air.throughBlue);
  equation
    red=accumulated.red;
    green=accumulated.green;
    blue=accumulated.blue;
    throughRed=accumulated.throughRed;
    throughGreen=accumulated.throughGreen;
    throughBlue=accumulated.throughBlue;
    opaque=accumulated.opaque;
    groundLight=air.groundLight;
  end ColumnStep;

  annotation(Documentation(info="<html>
<p>Each pixel starts with <code>Column</code>. A ray into space has no air samples.
A ray intersecting clouds visits the near clear air, the cloud deck and the far clear air in order.
<code>Band</code> skips empty spans, including a span behind the observer or below ground.</p>
<p>For each cell, <code>Probe</code> supplies the map coordinates and the distance travelled in metres.
The renderer samples the maps there and feeds the channels to <code>ColumnStep</code>.
Start with zero radiance and unit transmission. A zero-length probe at the first ground hit
gives the surface illumination without adding another layer of air.</p>
</html>"));
end EarthPlanet;
