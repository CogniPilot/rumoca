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
end EarthPlanet;
