within Rumoca.Rendering;
package CityFinish "Street trees, glazed rooms and sky for the coastal and pedestrian previews"
  model CitySky "Three cloud scales above a clear horizon"
    input Real x,y,z;
    output Real red,green,blue;
  protected
    Real h,u,v,clearWeight,cloudWeight;
    ViewSample.PrimaryRay ray(x=x,y=y,z=z,eyeX=0,eyeY=0,eyeZ=0);
    ValueNoise bank(x=u,y=v,phaseX=127.1,phaseY=311.7,gain=43758.55);
    ValueNoise cell(x=2.3*u,y=2.3*v,phaseX=127.1,phaseY=311.7,gain=43758.55);
    ValueNoise wisp(x=4.2*u,y=4.2*v,phaseX=127.1,phaseY=311.7,gain=43758.55);
    SurfaceDetail.Ramp cloud(value=.62*bank.amplitude+.26*cell.amplitude+.12*wisp.amplitude,
      lower=.57,upper=.74);
    SurfaceDetail.Ramp altitude(value=h,lower=.06,upper=.30);
  equation
    h=max(0,ray.rayY);
    u=ray.rayX/(.23+h)*2.7;
    v=ray.rayZ/(.23+h)*2.7;
    clearWeight=h^.44;
    cloudWeight=.49*cloud.fraction*altitude.fraction;
    red=(.50*(1-clearWeight)+.09*clearWeight)*(1-cloudWeight)+.70*cloudWeight;
    green=(.68*(1-clearWeight)+.29*clearWeight)*(1-cloudWeight)+.79*cloudWeight;
    blue=(.85*(1-clearWeight)+.61*clearWeight)*(1-cloudWeight)+.89*cloudWeight;
  end CitySky;

  model CityTree "Wind projected into the tree frame, anchored at the foot of the trunk"
    input Real seconds,bottom,height,leaf,x,y,z,originX,originZ;
    input Real axisXX,axisXZ,axisZX,axisZZ;
    output Real pointX,pointZ;
  protected
    Real h,phase,gust,flutter,windX,windZ;
    ViewSample.PrimaryRay localX(x=axisXX,y=0,z=axisXZ,eyeX=0,eyeY=0,eyeZ=0);
    ViewSample.PrimaryRay localZ(x=axisZX,y=0,z=axisZZ,eyeX=0,eyeY=0,eyeZ=0);
  equation
    h=min(1,max(0,(y-bottom)/max(1e-7,height)));
    phase=(.92*originX+.39*originZ)*.27;
    gust=.17+.13*sin(seconds*1.63-phase)+.075*sin(seconds*2.83+phase*.6);
    flutter=leaf*.038*sin(seconds*7.2+y*4+x*5+phase);
    windX=.92*localX.rayX+.39*localX.rayZ;
    windZ=.92*localZ.rayX+.39*localZ.rayZ;
    pointX=x+h*h*(gust*windX-flutter*windZ);
    pointZ=z+h*h*(gust*windZ+flutter*windX);
  end CityTree;

  model CityPane "Room texture coordinates, world corner and viewing angle of one window sample"
    input Real u,v,ux,vx,uy,vy;
    input Real viewX,viewY,viewZ,dxX,dxY,dxZ,dyX,dyY,dyZ;
    input Real worldX,worldY,worldZ,wxX,wxY,wxZ,wyX,wyY,wyZ;
    output Real texU,texV,originX,originY,originZ,incidence,lookY;
  protected
    Real det,orientation,area,rightX,rightY,rightZ,upX,upY,upZ,width,height;
    Real rx,ry,rz,tx,ty,tz,nx,ny,nz,normalLength;
    ViewSample.PrimaryRay look(x=viewX,y=viewY,z=viewZ,eyeX=0,eyeY=0,eyeZ=0);
    CityRoom room(u=u,v=v,along=look.rayX*rx+lookY*ry+look.rayZ*rz,
      across=look.rayX*tx+lookY*ty+look.rayZ*tz,incidence=incidence,width=width,height=height);
    CityCorner x(ux=ux,vx=vx,uy=uy,vy=vy,u=room.entryU,v=room.entryV,
      orientation=orientation,area=area,position=worldX,dx=wxX,dy=wyX);
    CityCorner y(ux=ux,vx=vx,uy=uy,vy=vy,u=room.entryU,v=room.entryV,
      orientation=orientation,area=area,position=worldY,dx=wxY,dy=wyY);
    CityCorner z(ux=ux,vx=vx,uy=uy,vy=vy,u=room.entryU,v=room.entryV,
      orientation=orientation,area=area,position=worldZ,dx=wxZ,dy=wyZ);
  equation
    det=ux*vy-vx*uy;
    orientation=noEvent(if det>0 then 1 elseif det<0 then -1 else 0);
    area=max(abs(det),1e-12);
    rightX=orientation*(dxX*vy-dyX*vx);
    rightY=orientation*(dxY*vy-dyY*vx);
    rightZ=orientation*(dxZ*vy-dyZ*vx);
    upX=orientation*(dyX*ux-dxX*uy);
    upY=orientation*(dyY*ux-dxY*uy);
    upZ=orientation*(dyZ*ux-dxZ*uy);
    width=max(sqrt(rightX*rightX+rightY*rightY+rightZ*rightZ),1e-7);
    height=max(sqrt(upX*upX+upY*upY+upZ*upZ),1e-7);
    rx=rightX/width;
    ry=rightY/width;
    rz=rightZ/width;
    tx=upX/height;
    ty=upY/height;
    tz=upZ/height;
    nx=ry*tz-rz*ty;
    ny=rz*tx-rx*tz;
    nz=rx*ty-ry*tx;
    normalLength=max(sqrt(nx*nx+ny*ny+nz*nz),1e-7);
    lookY=look.rayY;
    incidence=look.rayX*(nx/normalLength)+lookY*(ny/normalLength)+look.rayZ*(nz/normalLength);
    texU=room.texU;
    texV=room.texV;
    originX=x.origin;
    originY=y.origin;
    originZ=z.origin;
  end CityPane;

  model CityRoom "Reproject the first hit on the virtual walls, floor, ceiling or back"
    input Real u,v,along,across,incidence,width,height;
    output Real texU,texV,entryU,entryV;
  protected
    Real scale,slopeU,slopeV,travelU,travelV,depth;
  equation
    scale=(width+height)*.5;
    slopeU=along*scale/width/max(.025,abs(incidence));
    slopeV=across*scale/height/max(.025,abs(incidence));
    entryU=min(.999,max(.001,u));
    entryV=min(.999,max(.001,v));
    travelU=abs(noEvent(if slopeU>=0 then 1 else 0)-entryU)/max(abs(slopeU),1e-6);
    travelV=abs(noEvent(if slopeV>=0 then 1 else 0)-entryV)/max(abs(slopeV),1e-6);
    depth=min(.84,min(travelU,travelV));
    texU=.5+((entryU+depth*slopeU)-.5)/(1+.85*depth);
    texV=.5+((entryV+depth*slopeV)-.5)/(1+.85*depth);
  end CityRoom;

  model CityCorner "One coordinate of the world-space window corner"
    input Real ux,vx,uy,vy,u,v,orientation,area,position,dx,dy;
    output Real origin;
  equation
    origin=position-orientation*((dx*vy-dy*vx)*u+(dy*ux-dx*uy)*v)/area;
  end CityCorner;

  model CityGlass "Stable illumination per room and grazing reflection of the sky"
    input Real x,y,z,incidence,lookY,roomR,roomG,roomB;
    output Real red,green,blue;
  protected
    Real seed,reflection,horizon,gain;
    SurfaceDetail.Ramp occupied(value=seed-noEvent(floor(seed)),lower=.08,upper=.46);
  equation
    seed=sin(noEvent(floor(2*x+.37))*12.9898+noEvent(floor(2*y+.17))*78.233+
        noEvent(floor(2*z+.43))*37.719)*43758.5453;
    reflection=.04+.52*abs(1-max(.025,abs(incidence)))^4;
    horizon=min(1,max(0,.45-.65*lookY));
    gain=.24+.76*occupied.fraction;
    red=roomR*gain*(1-reflection)+(.16+.17*horizon)*reflection;
    green=roomG*gain*(1-reflection)+(.22+.22*horizon)*reflection;
    blue=roomB*gain*(1-reflection)+(.31+.29*horizon)*reflection;
  end CityGlass;
end CityFinish;
