// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package OceanMesh "Water surface, weather and exposure at an ocean observation"
  import Rumoca.Rendering.SurfaceDetail.Ramp;

  model GridRing "Nested square lattice with an open centre and a final row at the horizon"
    input Real segments,horizon,previousCell;
    output Real cell,side,lower,upper,first,edge,limit,vertices,indices,last;
  protected
    Real halfWidth,opening,radius,extent,empty,covered;
  equation
    halfWidth=segments/2;
    cell=noEvent(if previousCell>0 then 2*previousCell elseif segments>=192 then 1/16
      elseif segments>=96 then 1/8 else 1/4);
    extent=cell*halfWidth;
    last=noEvent(if extent>=550 then 1 else 0);
    radius=halfWidth+last;
    side=2*radius+1;
    edge=noEvent(if last>0 then horizon else extent);
    first=(1-radius)*cell "First interior coordinate after the negative edge";
    limit=noEvent(if last>0 then 0 else extent) "Zero disables edge morphing on the last ring";
    opening=noEvent(if previousCell>0 then halfWidth/2 else 0);
    lower=radius-opening;
    upper=radius+opening;
    // Retain the boundary vertices for the seam, exclude all cells inside it.
    empty=max(0,-noEvent(floor(-upper))-noEvent(floor(lower))-1);
    covered=noEvent(floor(upper))-noEvent(floor(lower));
    vertices=side*side-empty*empty;
    indices=6*((side-1)^2-covered*covered);
  end GridRing;

  model GridProfile "Match foam, small-wave shading and sky resolution to the displayed grid"
    input Real mesh,foam,sky,detail,mobile,compact,vertexSlope,hobie,drawRange,requestedSpray;
    output Real segments,horizon,whitecaps,nearRange,farRange,vertex,skyWidth,skyHeight,spray;
  protected
    Real smallGrid,lowCat,foamLimit;
  equation
    smallGrid=mobile*compact;
    lowCat=mobile*hobie*vertexSlope;
    segments=noEvent(if lowCat>0 then 48 elseif smallGrid>0 or mesh<=0 then 96 else mesh);
    horizon=drawRange+128;
    foamLimit=noEvent(if smallGrid>0 then 320 else 512);
    whitecaps=noEvent(if lowCat>0 then 192 elseif mobile>0 then min(foam,foamLimit) else foam);
    vertex=max(vertexSlope,smallGrid);
    nearRange=noEvent(if vertex>0 then 4 else 9);
    farRange=noEvent(if vertex>0 then 10 else 21);
    skyWidth=noEvent(floor(768*sky+.5));
    skyHeight=noEvent(floor(192*sky+.5));
    spray=noEvent(if requestedSpray>=0 then requestedSpray elseif detail>=2 then 1 else 0);
  end GridProfile;

  model BoundedLight "Opposing solar and lunar directions in ENU for a surveyed water surface"
    input Real x,y,z,yUp;
    output Real sunE,sunN,sunU,moonE,moonN,moonU;
  protected
    SceneFrame.Enu enu(x=x,y=y,z=z);
    Real length,inverse;
  equation
    length=sqrt(x*x+y*y+z*z);
    inverse=1/noEvent(if length>0 then length else 1);
    sunE=x*inverse;
    sunN=noEvent(if yUp>0 then enu.north else y)*inverse;
    sunU=noEvent(if yUp>0 then enu.up else z)*inverse;
    moonE=-sunE;
    moonN=-sunN;
    moonU=-sunU;
  end BoundedLight;

  model CloudTravel "Advection since the survey clock origin in metres"
    input Real east,north,clock_s;
    output Real dx,dy;
  equation
    dx=east*clock_s;
    dy=north*clock_s;
  end CloudTravel;

  model WakeWindow "Suppress periodic images of a hull at the edge of the spectral tile"
    input Real radius,period;
    output Real weight;
  protected
    Ramp edge(value=radius/period,lower=.35,upper=.49);
  equation
    weight=1-edge.fraction;
  end WakeWindow;

  model SwellPhase "Phase relative to the local spectral origin"
    input Real east,north,originEast,originNorth,phase,kx,ky;
    output Real angle;
  equation
    angle=phase+(east-originEast)*kx+(north-originNorth)*ky;
  end SwellPhase;

  model LocalAxes "Rotate an ENU sample into hull or wind coordinates"
    input Real east,north,originEast,originNorth,heading;
    output Real along,across;
  protected
    Real dx,dy;
  equation
    dx=east-originEast;
    dy=north-originNorth;
    along=cos(heading)*dx+sin(heading)*dy;
    across=cos(heading)*dy-sin(heading)*dx;
  end LocalAxes;

  model HarborGain "Relative wave amplitude inside the breakwater"
    input Real east,north;
    output Real gain;
  protected
    Ramp shelter(value=sqrt(((east-46)/27)^2+((north-17)/16)^2),lower=.45,upper=1.1);
  equation
    gain=.32+.68*shelter.fraction;
  end HarborGain;

  model Exposure "Short waves in the lee of a swell"
    input Real gain,amplitude,phase,projectedWaveNumber;
    output Real scale;
  protected
    Ramp lee(value=-amplitude*cos(phase)*projectedWaveNumber,lower=.015,upper=.15);
  equation
    scale=gain*(1-.62*lee.fraction);
  end Exposure;

  model SurfaceLevel "Ambient water elevation before local displacements"
    input Real tide,gain,amplitude,phase,spectralHeight;
    output Real height;
  equation
    height=tide+gain*(amplitude*sin(phase)+spectralHeight);
  end SurfaceLevel;

  model SwimmerTap "Coordinates and edge attenuation of a four-layer animal wake"
    input Real east,north,centerEast,centerNorth,width,layer;
    output Real u,v,gain;
  protected
    Real x,y;
    Ramp edge(value=max(abs(x),abs(y)),lower=.38,upper=.48);
  equation
    x=(east-centerEast)/width;
    y=(north-centerNorth)/width;
    u=.5+x;
    v=(.5+y+layer)*.25;
    gain=1-edge.fraction;
  end SwimmerTap;

  model SwimmerCell "Translate the same texture coordinates into a four-point host probe"
    input Real east,north,centerEast,centerNorth,width,size;
    output Real column,row,dx,dy,gain;
  protected
    SwimmerTap tap(east=east,north=north,centerEast=centerEast,centerNorth=centerNorth,width=width,layer=0);
    Real x,y;
  equation
    x=tap.u*size-.5;
    y=4*tap.v*size-.5;
    column=noEvent(floor(x));
    row=noEvent(floor(y));
    dx=x-column;
    dy=y-row;
    gain=tap.gain;
  end SwimmerCell;

  model SwimmerHeight "Bilinear elevation after attenuation at the wake boundary"
    input Real sw,se,nw,ne,dx,dy,gain;
    output Real height;
  equation
    height=gain*((1-dy)*((1-dx)*sw+dx*se)+dy*((1-dx)*nw+dx*ne));
  end SwimmerHeight;

  model SwimmerTexel "Interleaved height, aeration and two central slopes"
    input Real height,foam,west,east,south,north,cell,halfFloat;
    output Real elevation,coverage,dx,dy;
  protected
    Real e,n;
  equation
    e=(east-west)/(2*cell);
    n=(north-south)/(2*cell);
    elevation=if noEvent(halfFloat>.5) then height else min(255,max(0,noEvent(floor(128.5+254*height))));
    coverage=if noEvent(halfFloat>.5) then foam else noEvent(floor(255*foam+.5));
    dx=if noEvent(halfFloat>.5) then e else min(255,max(0,noEvent(floor(128.5+127*e))));
    dy=if noEvent(halfFloat>.5) then n else min(255,max(0,noEvent(floor(128.5+127*n))));
  end SwimmerTexel;

  model SwimmerSample "Read an interpolated wake sample from floating point or normalized channels"
    input Real r,g,b,a,halfFloat,gain;
    output Real height,foam,dx,dy;
  equation
    height=gain*noEvent(if halfFloat>.5 then r else (255*r-128)/254);
    foam=gain*g;
    dx=gain*noEvent(if halfFloat>.5 then b else (255*b-128)/127);
    dy=gain*noEvent(if halfFloat>.5 then a else (255*a-128)/127);
  end SwimmerSample;

  model SwimmerBlend "Sample markers and water on the same simulation clock"
    input Real previous,current,blend;
    output Real value;
  equation
    value=(1-blend)*previous+blend*current;
  end SwimmerBlend;

  model WindSample "Decode the short gust and low-pass wind at one packed grid tap"
    input Real air0,air1,wave0,wave1,blend,windRange;
    output Real current,wave;
  equation
    current=windRange*((1-blend)*air0+blend*air1);
    wave=windRange*((1-blend)*wave0+blend*wave1);
  end WindSample;

  model FinTrace "Align consecutive displacement fields near a moving fin"
    input Real east,north,finX,finY,deltaX,deltaY,blend;
    output Real oldEast,oldNorth,newEast,newNorth;
  protected
    Real x,y,dx,dy;
    Ramp edge(value=sqrt(x*x+y*y),lower=.45,upper=1.30);
  equation
    x=east-(finX-(1-blend)*deltaX);
    y=north-(finY-(1-blend)*deltaY);
    dx=(1-edge.fraction)*deltaX;
    dy=(1-edge.fraction)*deltaY;
    oldEast=east-blend*dx;
    oldNorth=north-blend*dy;
    newEast=east+(1-blend)*dx;
    newNorth=north+(1-blend)*dy;
  end FinTrace;

  model BowMargin "Fade local foam across the boundary of the measured region"
    input Real x,y,xMin,yMin,xMax,yMax;
    output Real gain;
  protected
    Ramp edge(value=min(min(x-xMin,xMax-x),min(y-yMin,yMax-y)),lower=0,upper=.20);
  equation
    gain=edge.fraction;
  end BowMargin;

  model BowFoamTap "Bilinear atlas position and edge weight of the fine hull patch"
    input Real x,y,xMin,yMin,xMax,yMax,spacing;
    output Real column,row,gain;
  protected
    BowMargin edge(x=x,y=y,xMin=xMin,yMin=yMin,xMax=xMax,yMax=yMax);
  equation
    column=(x-xMin)/spacing;
    row=(y-yMin)/spacing;
    gain=edge.gain;
  end BowFoamTap;

  model BowCoverage "Blend consecutive entrainment samples at the patch edge"
    input Real previous,current,blend,gain;
    output Real coverage;
  protected
    SwimmerBlend sampleValue(previous=previous,current=current,blend=blend);
  equation
    coverage=gain*sampleValue.value;
  end BowCoverage;

  model Slope "Central difference of measured and analytic wave components"
    input Real eastDiff,northDiff,stepSize,amplitude,phase,kx,ky;
    output Real dx,dy;
  protected
    Real slope;
  equation
    slope=amplitude*cos(phase);
    dx=(.5*eastDiff+slope*sin(stepSize*kx))/stepSize;
    dy=(.5*northDiff+slope*sin(stepSize*ky))/stepSize;
  end Slope;

  model SurfaceGradient "Combine the incident grid and local bow differences at their own spacings"
    input Real east,west,north,south,spacing,amplitude,phase,kx,ky;
    input Real bowEast,bowWest,bowNorth,bowSouth,bowSpacing;
    output Real dx,dy;
  protected
    Slope sea(eastDiff=east-west,northDiff=north-south,stepSize=spacing,
      amplitude=amplitude,phase=phase,kx=kx,ky=ky);
  equation
    dx=sea.dx+(bowEast-bowWest)/(2*max(1e-6,bowSpacing));
    dy=sea.dy+(bowNorth-bowSouth)/(2*max(1e-6,bowSpacing));
  end SurfaceGradient;

  model WindMode "Elevation contribution from one short-wave Fourier coefficient"
    input Real along,across,kx,ky,amplitude,phase;
    output Real height;
  equation
    height=amplitude*cos(along*kx+across*ky+phase);
  end WindMode;

  model WaveDetail "Attenuate short waves near the wake and at the edge of the mesh"
    input Real span,nearRange,farRange,boatRange,hullWake,wind;
    output Real gain;
  protected
    Ramp edge(value=span,lower=nearRange,upper=max(nearRange+.001,farRange));
    Ramp wake(value=boatRange,lower=2.8,upper=5);
  equation
    gain=noEvent(if wind<=2 then 0 else (1-edge.fraction)*(1-hullWake*(1-wake.fraction)));
  end WaveDetail;

  model Lift "Steepen wind crests without raising the troughs"
    input Real height,wind,detail,exposure;
    output Real elevation;
  protected
    Ramp breaking(value=wind,lower=4,upper=12);
    Real lift;
  equation
    lift=3.1*max(0,height)^2;
    elevation=detail*exposure*(height+.17*lift/(.17+lift)*breaking.fraction);
  end Lift;

  model Precipitation "Both endpoints of one falling streak share a wrapping origin"
    input Real seedX,seedY,seedZ,dx,dy,clock,windX,windY,eyeX,eyeY,eyeZ,tail,snow;
    output Real x,y,z;
  protected
    Real speed,u,v,w;
  equation
    speed=(9+4*seedX)*(1-snow)+(.7+.65*seedX)*snow;
    u=seedX+(dx-eyeX)/28+.5;
    v=seedY+(dy-eyeY)/28+.5;
    w=seedZ-(clock*speed+eyeZ)/18+.5;
    x=eyeX+28*(u-noEvent(floor(u))-.5)+tail*(.045*snow-.017*windX*(1-snow));
    y=eyeY+28*(v-noEvent(floor(v))-.5)-tail*.017*windY*(1-snow);
    z=eyeZ+18*(w-noEvent(floor(w))-.5)+tail*(.055*snow+.017*speed*(1-snow));
  end Precipitation;

  model Streak "Weather particle color and fade at the surface"
    input Real gain,submerged,range_m,height,seedY,flash,snow;
    output Real red,green,blue,opacity;
  protected
    Ramp fade(value=range_m,lower=10,upper=14);
    Ramp air(value=height,lower=0,upper=.12);
  equation
    red=.67;
    green=.76;
    blue=.83;
    opacity=gain*(1-submerged)*(1-fade.fraction)*air.fraction*(.23+.16*seedY+.25*flash+.21*snow);
  end Streak;

  model CloudLight "Local illumination of low maritime cloud sprites"
    input Real u,v,lightX,lightY,lightZ;
    output Real gain;
  protected
    Real x,y,z;
  equation
    x=2*u-1;
    y=2*v-1;
    z=sqrt(max(.02,1-x*x-y*y));
    gain=.70+.30*max(0,(x*lightX+y*lightY+z*lightZ)/sqrt(x*x+y*y+z*z));
  end CloudLight;
  annotation(Documentation(info="<html>
<p><code>GridRing</code> builds nested squares that reach the horizon. When adding a local
wake to the incident sea, use <code>SurfaceGradient</code> to account for the different sample
spacings of the two height fields.</p>
</html>"));
end OceanMesh;
