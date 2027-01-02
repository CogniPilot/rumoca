// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package RasterMaterial "Visible surfaces, illumination and weather at raster samples"
  model RasterPosition "Split camera coordinates before adding local instrument geometry"
    input Real x,y,z,tailX,tailY,tailZ,eyeX,eyeY,eyeZ,eyeTailX,eyeTailY,eyeTailZ;
    input Real localX,localY,localZ,upX,upY,upZ;
    output Real worldX,worldY,worldZ,viewX,viewY,viewZ,height;
  equation
    worldX=x+localX;
    worldY=y+localY;
    worldZ=z+localZ;
    viewX=(x-eyeX)+(tailX-eyeTailX)+localX;
    viewY=(y-eyeY)+(tailY-eyeTailY)+localY;
    viewZ=(z-eyeZ)+(tailZ-eyeTailZ)+localZ;
    height=worldX*upX+worldY*upY+worldZ*upZ;
  end RasterPosition;

  model FaceOrientation "Select the authored side and orient its normal and shadow receiver"
    input Real rasterFront,winding,side,nx,ny,nz,x,y,z,bias;
    output Real front,visible,normalX,normalY,normalZ,shadowX,shadowY,shadowZ;
  protected
    Real orientation,gain;
  equation
    orientation=noEvent(if winding>0 then 2*rasterFront-1 else 1-2*rasterFront);
    front=(1+orientation)*0.5;
    visible=noEvent(if side*orientation<0 then 0 else 1);
    gain=orientation/max(1e-15,sqrt(nx*nx+ny*ny+nz*nz));
    normalX=nx*gain;
    normalY=ny*gain;
    normalZ=nz*gain;
    shadowX=x+bias*normalX;
    shadowY=y+bias*normalY;
    shadowZ=z+bias*normalZ;
  end FaceOrientation;

  model RasterColor "Linear base color and material selection for a covered pixel"
    input Real r,g,b,a,tintR,tintG,tintB,tintA,vr,vg,vb,weight,terrain,scaleX,scaleY,bump;
    output Real red,green,blue,alpha,layer;
  equation
    red=r*tintR*(1+weight*(vr-1));
    green=g*tintG*(1+weight*(vg-1));
    blue=b*tintB*(1+weight*(vb-1));
    alpha=a*tintA;
    layer=noEvent(if terrain>0.5 then 3 else if abs(scaleX)+abs(scaleY)>0 then 2
      else if abs(bump)>0 then 1 else 0);
  end RasterColor;

  model PrintRegion "Local coordinates and gradients of a two-sided decal"
    input Real u,v,ux,vx,uy,vy,left,top,width,height,front;
    output Real printU,printV,duX,dvX,duY,dvY,visible;
  protected
    Real x,y,scaleX,scaleY;
  equation
    x=(u-left)/max(1e-15,width);
    y=(v-top)/max(1e-15,height);
    scaleX=(2*front-1)/max(1e-15,width);
    scaleY=1/max(1e-15,height);
    printU=noEvent(if front>0 then x else 1-x);
    printV=y;
    duX=ux*scaleX;
    dvX=vx*scaleY;
    duY=uy*scaleX;
    dvY=vy*scaleY;
    visible=noEvent(if min(width,height)<=0 or min(x,y)<0 or max(x,y)>1 then 0 else 1);
  end PrintRegion;

  model TerrainCoordinates "Two decorrelated texture scales and relief samples on the horizontal plane"
    input Real x,y,position "Set position to zero for derivatives";
    output Real coarseU,coarseV,fineU,fineV,uLeft,uRight,vDown,vUp;
  equation
    coarseU=0.094*x+0.74*position;
    coarseV=0.094*y+0.23*position;
    fineU=0.19*(0.78*x+0.626*y)+0.38*position;
    fineV=0.19*(0.78*y-0.626*x)+0.77*position;
    uLeft=fineU-0.002;
    uRight=fineU+0.002;
    vDown=fineV-0.002;
    vUp=fineV+0.002;
  end TerrainCoordinates;

  model TerrainSample "Blend sand detail and perturb its normal by the measured relief gradient"
    input Real x,y,vr,vg,vb,weight,nx,ny,nz,cr,cg,cb,fr,fg,fb,left,right,lower,upper;
    output Real red,green,blue,normalX,normalY,normalZ;
  protected
    SurfaceDetail.Ramp band(value=sin(0.29*x)*sin(0.34*y),lower=-0.6,upper=0.6);
    Real dx,dy,sx,sy,lengthM;
  equation
    red=(cr+band.fraction*(fr-cr))*(1+0.58*weight*(vr-1));
    green=(cg+band.fraction*(fg-cg))*(1+0.58*weight*(vg-1));
    blue=(cb+band.fraction*(fb-cb))*(1+0.58*weight*(vb-1));
    dx=right-left;
    dy=upper-lower;
    sx=nx-0.26*(0.78*dx-0.626*dy);
    sy=ny-0.26*(0.626*dx+0.78*dy);
    lengthM=max(1e-15,sqrt(sx*sx+sy*sy+nz*nz));
    normalX=sx/lengthM;
    normalY=sy/lengthM;
    normalZ=nz/lengthM;
  end TerrainSample;

  model ReliefNormal "Transform either tangent-space normals or height samples into a world normal"
    input Real nx,ny,nz,dxX,dxY,dxZ,dyX,dyY,dyZ,ux,vx,uy,vy;
    input Real layer,scaleX,scaleY,bump,r,g,b;
    output Real normalX,normalY,normalZ;
  protected
    Real ax,ay,az,bx,by,bz,det,tx,ty,tz,sx,sy,sz,span,du,dv,height;
    Real m,x,y,z,lengthM,valid,bumpGain,mapGain;
  equation
    ax=dyY*nz-dyZ*ny;
    ay=dyZ*nx-dyX*nz;
    az=dyX*ny-dyY*nx;
    bx=ny*dxZ-nz*dxY;
    by=nz*dxX-nx*dxZ;
    bz=nx*dxY-ny*dxX;
    det=dxX*ax+dxY*ay+dxZ*az;
    tx=ax*ux+bx*uy;
    ty=ay*ux+by*uy;
    tz=az*ux+bz*uy;
    sx=ax*vx+bx*vy;
    sy=ay*vx+by*vy;
    sz=az*vx+bz*vy;
    span=max(tx*tx+ty*ty+tz*tz,sx*sx+sy*sy+sz*sz);
    bumpGain=noEvent(if det<0 then bump else -bump);
    mapGain=1/max(1e-15,sqrt(span));
    m=noEvent(if layer>1 then mapGain else bumpGain);
    du=noEvent(if layer>1 then (2*r-1)*scaleX else g-r);
    dv=noEvent(if layer>1 then (2*g-1)*scaleY else b-r);
    height=noEvent(if layer>1 then 2*b-1 else abs(det));
    x=height*nx+m*noEvent(if layer>1 then du*tx+dv*sx else du*ax+dv*bx);
    y=height*ny+m*noEvent(if layer>1 then du*ty+dv*sy else du*ay+dv*by);
    z=height*nz+m*noEvent(if layer>1 then du*tz+dv*sz else du*az+dv*bz);
    lengthM=max(1e-15,sqrt(x*x+y*y+z*z));
    valid=noEvent(if layer>1 then span-1e-12 else abs(det)-1e-10);
    normalX=noEvent(if valid<0 then nx else x/lengthM);
    normalY=noEvent(if valid<0 then ny else y/lengthM);
    normalZ=noEvent(if valid<0 then nz else z/lengthM);
  end ReliefNormal;

  model ShadowFootprint "Four depth comparisons with a soft edge at the shadow map boundary"
    input Real clipX,clipY,clipZ,texel;
    output Real left,right,lower,upper,depth,weight;
  protected
    Real u,v,edge;
    SurfaceDetail.Ramp ramp(value=edge,lower=0.002,upper=0.08);
  equation
    u=0.5+clipX*0.5;
    v=0.5-clipY*0.5;
    depth=0.5*(1+clipZ)-0.00022;
    edge=min(min(u,v),min(1-u,1-v));
    left=u-0.8*texel;
    right=u+0.8*texel;
    lower=v-0.8*texel;
    upper=v+0.8*texel;
    weight=noEvent(if depth<=0 or depth>=1 then 0 else ramp.fraction);
  end ShadowFootprint;

  model SunExposure "Sunlight after the four shadow comparisons"
    input Real facing,weight,a,b,c,d;
    output Real cosine;
  equation
    cosine=facing*(1+weight*(0.25*(a+b+c+d)-1));
  end SunExposure;

  model Incidence "Sun angles in the local vertical frame of the surface"
    input Real upX,upY,upZ,sunX,sunY,sunZ,nx,ny,nz;
    output Real lightX,lightY,lightZ,sunUp,facing,normalUp;
  protected
    ViewSample.PrimaryRay source(x=sunX,y=sunY,z=sunZ,eyeX=0,eyeY=0,eyeZ=0);
  equation
    lightX=source.rayX;
    lightY=source.rayY;
    lightZ=source.rayZ;
    sunUp=sunX*upX+sunY*upY+sunZ*upZ;
    facing=nx*lightX+ny*lightY+nz*lightZ;
    normalUp=nx*upX+ny*upY+nz*upZ;
  end Incidence;

  model ViewSegment "Viewing direction, waterline clipping and sunlight along a view path"
    input Real x,y,z,eyeX,eyeY,eyeZ,eyeDepth,height,tide,water,clipping;
    input Real upX,upY,upZ,sunX,sunY,sunZ,nx,ny,nz,moon,opacity,cutoff,emission,receiver,texel;
    output Real visible,unlit,shore,depth,path,fill,normalUp,facing,useShadow,shaft;
    output Real lightX,lightY,lightZ,viewX,viewY,viewZ,sunUp;
  protected
    Real vertical,submerged,fraction;
    ViewSample.PrimaryRay ray(x=x,y=y,z=z,eyeX=eyeX,eyeY=eyeY,eyeZ=eyeZ);
    Incidence sun(upX=upX,upY=upY,upZ=upZ,sunX=sunX,sunY=sunY,sunZ=sunZ,nx=nx,ny=ny,nz=nz);
    SurfaceDetail.Ramp dusk(value=sun.sunUp,lower=-0.10,upper=0.08);
  equation
    viewX=ray.rayX;
    viewY=ray.rayY;
    viewZ=ray.rayZ;
    lightX=sun.lightX;
    lightY=sun.lightY;
    lightZ=sun.lightZ;
    sunUp=sun.sunUp;
    shore=height-tide;
    visible=noEvent(if opacity<cutoff or shore*clipping<0 then 0 else 1);
    unlit=noEvent(if emission<0 then 1 else 0);
    depth=water*max(0,-shore);
    vertical=abs(height-(eyeX*upX+eyeY*upY+eyeZ*upZ));
    submerged=noEvent(if eyeDepth>0 then eyeDepth else depth);
    fraction=noEvent(if min(depth,eyeDepth)>0 then 1 else min(1,max(0,submerged/max(0.0001,vertical))));
    path=ray.rangeM*fraction;
    fill=(0.15+0.85*dusk.fraction)*(1-0.7*(1-moon)*(1-dusk.fraction))*exp(-0.045*eyeDepth);
    shaft=noEvent(if min(eyeDepth,path)>0 then 1 else 0);
    facing=sun.facing;
    normalUp=sun.normalUp;
    useShadow=noEvent(if min(receiver,min(texel,facing))>0 then 1 else 0);
  end ViewSegment;

  model DryFinish "Negative roughness denotes a material with no reflective finish"
    input Real rough,path;
    output Real enabled;
  equation
    enabled=noEvent(if rough>=0 and path<=0 then 1 else 0);
  end DryFinish;

  model LocalSurface "Scene-linear surface in a local east, up, south frame"
    input Real x,y,z,eyeX,eyeY,eyeZ,tide,water,nx,ny,nz,sunX,sunY,sunZ,visibility;
    input Real r,g,b,opacity,metal,rough,emission,waveTime;
    input Real separateLighting "A later pass supplies direct and lunar light in air";
    input Real airOverlay "The depth-aware atmosphere pass covers this surface";
    input Real opticalRange "Meteorological visibility in metres, or zero without a weather sample";
    input Real fabricOpacity,fabricHeight,printRed,printGreen,printBlue,printCoverage;
    output Real red,green,blue,baseR,baseG,baseB,viewX,viewY,viewZ,facing,sunUp;
    output Real path,fill,haze,reflective;
  protected
    Real height,gain;
    ViewSample.PrimaryRay ray(x=x,y=y,z=z,eyeX=eyeX,eyeY=eyeY,eyeZ=eyeZ);
    Incidence sun(upX=0,upY=1,upZ=0,sunX=sunX,sunY=sunY,sunZ=sunZ,nx=nx,ny=ny,nz=nz);
    SurfaceDetail.SurfacePath medium(observer_m=eyeY,visibility_m=opticalRange,
      eyeHeight=noEvent(if water>0 then eyeY-tide else 1),pointHeight=height,
      range_m=ray.rangeM,sunUp=sun.sunUp);
    SurfaceDetail.Reflection coat(metalness=metal,roughness=rough,transparent=1-opacity);
    DryFinish finish(rough=rough,path=medium.path);
    Surface material(red=baseR,green=baseG,blue=baseB,normalUp=sun.normalUp,facing=facing,
      emission=emission,sandWeight=0,shoreElevation=height,waterPath=path,objectDepth=medium.depth,
      waterLight=fill,lampLight=0,east=x,north=-z,waveTime=waveTime,fabricOpacity=fabricOpacity,
      fabricHeight=fabricHeight,printRed=printRed,printGreen=printGreen,printBlue=printBlue,
      printCoverage=printCoverage);
  equation
    height=noEvent(if water>0 then y-tide else 1);
    viewX=ray.rayX;
    viewY=ray.rayY;
    viewZ=ray.rayZ;
    sunUp=sun.sunUp;
    facing=visibility*sun.facing;
    path=medium.path;
    fill=medium.fill;
    gain=noEvent(if path>0 then fill else if separateLighting>0 then 1
      else fill+min(1,max(0,emission))*(1-fill));
    haze=noEvent(if airOverlay>0 or (water<=0 and opticalRange<=0) then 0 else medium.haze);
    reflective=coat.reflective*finish.enabled;
    baseR=r*gain;
    baseG=g*gain;
    baseB=b*gain;
    red=material.linearRed;
    green=material.linearGreen;
    blue=material.linearBlue;
  end LocalSurface;

  model LampRay "Common direction, distance and incidence for one light falling on a surface"
    input Real x,y,z,originX,originY,originZ,axisX,axisY,axisZ,nx,ny,nz;
    output Real rangeM,axisCos,incidence;
  protected
    Real dx,dy,dz;
  equation
    dx=x-originX;
    dy=y-originY;
    dz=z-originZ;
    rangeM=max(0.01,sqrt(dx*dx+dy*dy+dz*dz));
    axisCos=(dx*axisX+dy*axisY+dz*axisZ)/rangeM;
    incidence=-(dx*nx+dy*ny+dz*nz)/rangeM;
  end LampRay;

  model LampEnabled "Skip unused lamp slots before evaluating the light path"
    input Real power;
    output Real enabled;
  equation
    enabled=noEvent(if power>0 then 1 else 0);
  end LampEnabled;

  model RasterIrradiance "Accumulate local diffuse color and underwater fill along one light path"
    input Real x,y,z,originX,originY,originZ,axisX,axisY,axisZ,nx,ny,nz;
    input Real power,cone,reach,underwater,r,g,b;
    input Real previousR,previousG,previousB,previousFill;
    output Real red,green,blue,fillLight;
  protected
    LampRay ray(x=x,y=y,z=z,originX=originX,originY=originY,originZ=originZ,
      axisX=axisX,axisY=axisY,axisZ=axisZ,nx=nx,ny=ny,nz=nz);
    Real upper,angular,attenuation,irradiance;
    SurfaceDetail.Ramp penumbra(value=ray.axisCos,lower=cone,upper=upper);
    SurfaceDetail.Ramp edge(value=ray.rangeM,lower=0.68*reach,upper=max(0.000001,reach));
  equation
    upper=max(cone+0.000001,min(1,cone+0.09+0.03*underwater));
    angular=noEvent(if cone<0 and underwater<=0 then 1 else penumbra.fraction);
    attenuation=noEvent(if underwater>0 then exp(-0.11*ray.rangeM) else 1-edge.fraction);
    irradiance=max(0,power)*max(0,ray.incidence)*angular*attenuation/(1+ray.rangeM*ray.rangeM);
    red=previousR+r*irradiance;
    green=previousG+g*irradiance;
    blue=previousB+b*irradiance;
    fillLight=previousFill+noEvent(if underwater>0 then irradiance else 0);
  end RasterIrradiance;

  model RasterBeam "Add a deployed beam to the emission of a colored diffuse surface"
    input Real x,y,z,originX,originY,originZ,axisX,axisY,axisZ,nx,ny,nz;
    input Real reach,outerCos,innerCos,sunUp,r,g,b,baseR,baseG,baseB;
    input Real previousR,previousG,previousB;
    output Real red,green,blue;
  protected
    LampRay ray(x=x,y=y,z=z,originX=originX,originY=originY,originZ=originZ,
      axisX=axisX,axisY=axisY,axisZ=axisZ,nx=nx,ny=ny,nz=nz);
    BeamSample beam(range_m=ray.rangeM,reach_m=reach,incidence=ray.incidence,
      axisCos=ray.axisCos,coneCos=outerCos,innerCos=innerCos,sunUp=sunUp,red=r,green=g,blue=b);
  equation
    red=previousR+noEvent(if ray.rangeM<reach then beam.lampRed*baseR else 0);
    green=previousG+noEvent(if ray.rangeM<reach then beam.lampGreen*baseG else 0);
    blue=previousB+noEvent(if ray.rangeM<reach then beam.lampBlue*baseB else 0);
  end RasterBeam;

  model RasterIllumination "Chromatic correction for the common surface lighting model"
    input Real facing,normalUp,moon,day,solarR,solarG,solarB,localR,localG,localB,emission,lamp;
    output Real red,green,blue,totalLamp;
  protected
    Real lunar,direct,ambient,night,dayAmbient,peak,light,correction;
  equation
    lunar=moon*(1-day)*max(0,-facing)*0.048;
    direct=0.64*max(0,facing);
    ambient=0.48+0.18*normalUp;
    night=ambient*(1-day)*(0.13+0.87*moon);
    dayAmbient=ambient*day;
    peak=max(localR,max(localG,localB));
    totalLamp=lamp+peak;
    light=emission+lamp+dayAmbient;
    correction=ambient+direct+emission+totalLamp;
    red=max(0,(light+night*0.026+direct*day*solarR+0.51*lunar+localR)/correction)^(1/2.2);
    green=max(0,(light+night*0.035+direct*day*solarG+0.68*lunar+localG)/correction)^(1/2.2);
    blue=max(0,(light+night*0.056+direct*day*solarB+lunar+localB)/correction)^(1/2.2);
  end RasterIllumination;

  model RasterExposure "Apply colored light, add shafts and choose the dry surface finish"
    input Real r,g,b,gainR,gainG,gainB,shaftR,shaftG,shaftB,rough,path,glowR,glowG,glowB;
    output Real red,green,blue,mode;
  protected
    DryFinish finish(rough=rough,path=path);
  equation
    red=r*gainR+shaftR;
    green=g*gainG+shaftG;
    blue=b*gainB+shaftB;
    mode=noEvent(if finish.enabled>0 then 2 else if max(glowR,max(glowG,glowB))>0 then 1 else 0);
  end RasterExposure;

  model RasterLinear "Recover linear illumination before reflecting the sky or adding radiance"
    input Real r,g,b;
    output Real red,green,blue;
  equation
    red=max(0,r)^2.2;
    green=max(0,g)^2.2;
    blue=max(0,b)^2.2;
  end RasterLinear;

  model RasterRadiance "Composite self-emission and beam light before display encoding"
    input Real r,g,b,alpha,glowR,glowG,glowB;
    output Real red,green,blue,opacity;
  equation
    red=max(0,r+glowR)^(1/2.2);
    green=max(0,g+glowG)^(1/2.2);
    blue=max(0,b+glowB)^(1/2.2);
    opacity=alpha;
  end RasterRadiance;

  model BeaconPoint "Camera-facing strip spanning the beacon cone"
    input Real u,v,x,y,z,eyeX,eyeY,eyeZ,axisX,axisY,axisZ;
    output Real viewX,viewY,viewZ,axial,side;
  protected
    Real dx,dy,dz,px,py,pz,offset;
  equation
    dx=x-eyeX;
    dy=y-eyeY;
    dz=z-eyeZ;
    px=axisY*dz-axisZ*dy;
    py=axisZ*dx-axisX*dz;
    pz=axisX*dy-axisY*dx;
    axial=68*u;
    side=2*v-1;
    offset=side*(0.52+0.069*axial)/max(0.0001,sqrt(px*px+py*py+pz*pz));
    viewX=dx+axial*axisX+offset*px;
    viewY=dy+axial*axisY+offset*py;
    viewZ=dz+axial*axisZ+offset*pz;
  end BeaconPoint;

  model BeaconHaze "Forward scattering along the beacon cone"
    input Real axial,side,power;
    output Real red,green,blue;
  protected
    SurfaceDetail.Ramp edge(value=axial,lower=45,upper=68);
  equation
    red=power*exp(-4.8*side*side-0.062*axial)*(1-edge.fraction);
    green=0.91*red;
    blue=0.68*red;
  end BeaconHaze;

  model PrecipitationPoint "Rain and snow streaks in a repeating world volume around the observer"
    input Real seedX,seedY,seedZ,tip,snow,density,eyeX,eyeY,eyeZ,windX,windY,driftX,driftY,seconds,tide;
    output Real x,y,z,opacity;
  protected
    Real speed,u,v,w,distanceM;
    SurfaceDetail.Ramp edge(value=distanceM,lower=10,upper=14);
    SurfaceDetail.Ramp surface(value=z+eyeZ-tide,lower=0,upper=0.12);
  equation
    speed=(1-snow)*(9+4*seedX)+snow*(0.7+0.65*seedX);
    u=seedX+(driftX-eyeX)/28+0.5;
    v=seedY+(driftY-eyeY)/28+0.5;
    w=seedZ+(-seconds*speed-eyeZ)/18+0.5;
    x=(u-noEvent(floor(u))-0.5)*28+tip*(0.045*snow-0.017*windX*(1-snow));
    y=(v-noEvent(floor(v))-0.5)*28-tip*0.017*windY*(1-snow);
    z=(w-noEvent(floor(w))-0.5)*18+tip*(0.055*snow+0.017*speed*(1-snow));
    distanceM=sqrt(x*x+y*y+z*z);
    opacity=density*(0.23+0.16*seedY+0.21*snow)*(1-edge.fraction)*surface.fraction;
  end PrecipitationPoint;

  model PrecipitationColor "Visible streak color and interpolated coverage"
    input Real opacity;
    output Real red,green,blue,alpha;
  equation
    red=0.67;
    green=0.76;
    blue=0.83;
    alpha=opacity;
  end PrecipitationColor;
  annotation(Documentation(info="<html>
<p>Use <code>RasterPosition</code> when small geometry is far from the world origin. The view
calculation subtracts the eye position and its low-order remainder separately before adding
the local offset.</p>
</html>"));
end RasterMaterial;
