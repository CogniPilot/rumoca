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
    output Real widthM,heightM,pixelV "Pane dimensions and vertical UV span of a pixel";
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
    widthM=width/area;
    heightM=height/area;
    pixelV=abs(vx)+abs(vy);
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

  model RoomLighting "Stable illumination keyed by the upper-left corner of the pane"
    input Real x,y,z;
    output Real gain,phase;
  protected
    Real seed,address,lot;
    SurfaceDetail.Ramp shade(value=phase,lower=.08,upper=.46);
  equation
    // Keep the integer hash small enough to be exact on fragment hardware.
    address=noEvent(floor(2*x+.37))*37+noEvent(floor(2*y+.17))*67+
      noEvent(floor(2*z+.43))*89;
    lot=address-noEvent(floor(address/1024))*1024;
    seed=lot*(2*lot+73)+201;
    phase=seed/1024-noEvent(floor(seed/1024));
    gain=.24+.76*shade.fraction;
  end RoomLighting;

  model Blind "Roller shades and adjustable slats behind residential closed glazing"
    input Real phase "Stable room key in units of 1/1024";
    input Real widthM,heightM,v,pixelV "Dimensions, distance from head in UV, vertical pixel span";
    output Real drop,coverage,red,green,blue;
  protected
    Real key,choice,style,dye,pitch,edge,detail,hem,tone,footprint;
    // Closed glazing in older tiles has no use tag. Taper the treatment
    // outside the sizes of house and paired apartment windows.
    SurfaceDetail.Ramp wide(value=widthM,lower=.90,upper=1.15);
    SurfaceDetail.Ramp shop(value=widthM,lower=2.78,upper=3.12);
    SurfaceDetail.Ramp tall(value=heightM,lower=.96,upper=1.16);
    SurfaceDetail.Ramp fullHeight(value=heightM,lower=2.54,upper=2.72);
    SurfaceDetail.Ramp unresolved(value=pixelV*pitch,lower=.13,upper=.50);
  equation
    // Quantize the interpolated key before selecting decor. Each odd
    // multiplier permutes all 1024 rooms independently of camera motion.
    key=noEvent(floor(1024*phase+.5))/1024;
    choice=23*key-noEvent(floor(23*key));
    style=67*key-noEvent(floor(67*key));
    dye=41*key-noEvent(floor(41*key));
    drop=noEvent(if choice<.11 then 0 elseif choice<.23 then .20+2.6*(choice-.11)
      elseif choice<.52 then .70+.9*(choice-.23) else 1);
    footprint=max(.001,pixelV);
    coverage=wide.fraction*(1-shop.fraction)*tall.fraction*(1-fullHeight.fraction)*
      noEvent(if drop<=0 then 0 elseif drop>=1 then 1 else min(1,max(0,.5+(drop-v)/footprint)));
    // Slats disappear before aliasing, while the bottom rail and fabric
    // stay in pane coordinates as the virtual room moves in parallax.
    pitch=noEvent(if style<.35 then 24 else 36);
    edge=v*pitch-noEvent(floor(v*pitch));
    detail=noEvent(if style<.70 then .16*(edge-.5)-.30*max(0,1-6*edge) else 0);
    hem=max(0,1-abs(drop-v-.012)/.012);
    tone=(.20+.34*dye)*(1+(1-unresolved.fraction)*(detail-.29*hem));
    red=tone*(.90+.20*style);
    green=tone*(1-.04*style);
    blue=tone*(1.09-.35*style);
  end Blind;

  model CityGlass "Stable illumination per room and grazing reflection of the sky"
    input Real x,y,z,incidence,lookY,roomR,roomG,roomB;
    output Real red,green,blue;
  protected
    Real reflection,horizon,gain;
    RoomLighting room(x=x,y=y,z=z);
  equation
    reflection=.04+.52*abs(1-max(.025,abs(incidence)))^4;
    horizon=min(1,max(0,.45-.65*lookY));
    gain=room.gain;
    red=roomR*gain*(1-reflection)+(.16+.17*horizon)*reflection;
    green=roomG*gain*(1-reflection)+(.22+.22*horizon)*reflection;
    blue=roomB*gain*(1-reflection)+(.31+.29*horizon)*reflection;
  end CityGlass;

  model WindowLight "Close-range reflected sky over a virtual room behind a closed pane"
    input Real seconds;
    input Real x,y,z,rangeM,rough;
    input Real widthM,heightM,v,pixelV;
    input Real litR,litG,litB,roomR,roomG,roomB,skyR,skyG,skyB;
    input Real viewCos,lightCos,reflectedUp,reflectedSun,sunUp;
    output Real red,green,blue;
  protected
    RoomLighting room(x=x,y=y,z=z);
    PaneFinish finish(gain=room.gain,phase=room.phase,rangeM=rangeM,rough=rough,seconds=seconds,
      widthM=widthM,heightM=heightM,v=v,pixelV=pixelV,
      litR=litR,litG=litG,litB=litB,roomR=roomR,roomG=roomG,roomB=roomB,
      skyR=skyR,skyG=skyG,skyB=skyB,viewCos=viewCos,lightCos=lightCos,
      reflectedUp=reflectedUp,reflectedSun=reflectedSun,sunUp=sunUp);
  equation
    red=finish.red;
    green=finish.green;
    blue=finish.blue;
  end WindowLight;

  model Occupancy "One lamp and evening schedule for all representations of a room"
    input Real phase,seconds,sunUp;
    output Real light,active,day,greenRatio,blueRatio;
  protected
    Real tone,cycle,activity;
    SurfaceDetail.Ramp awake(value=activity,lower=.772,upper=.788);
    SurfaceDetail.Ramp daylight(value=sunUp,lower=-0.09,upper=0.25);
  equation
    // An independent 18–27 minute occupancy cycle per room. Only intermediate
    // keys switch. The other rooms stay lit or dark throughout the evening.
    tone=phase*53-noEvent(floor(phase*53));
    cycle=phase*29+seconds/(1080+540*tone);
    activity=phase+.14*(1-4*abs(cycle-noEvent(floor(cycle))-.5));
    greenRatio=.45+.36*tone;
    blueRatio=.15+.42*tone;
    day=daylight.fraction;
    active=awake.fraction;
    light=(.28+.23*(phase*19-noEvent(floor(phase*19))))*(1-day)*active;
  end Occupancy;

  model FacadeFinish "Window bays on a coarse wall, integrated over the pixel footprint"
    input Real u,v,ux,vx,uy,vy,seconds,sunUp,litR,litG,litB;
    output Real red,green,blue;
  protected
    Real column,row,du,dv,mask,wall,light;
    RoomLighting room(x=column,y=row,z=0);
    Occupancy lamp(phase=room.phase,seconds=seconds,sunUp=sunUp);
    SurfaceDetail.Ramp distant(value=max(du,dv),lower=.40,upper=1.2);
  equation
    column=noEvent(floor(u));
    row=noEvent(floor(v));
    du=max(.001,abs(ux)+abs(uy));
    dv=max(.001,abs(vx)+abs(vy));
    mask=min(1,max(0,.5+(.28-abs(u-column-.5))/du))*
      min(1,max(0,.5+(.26-abs(v-row-.5))/dv));
    // As bays become subpixel, integrate coverage and expected illumination
    // across the wall instead of flickering between individual rooms.
    wall=1-.42*(mask+(.2912-mask)*distant.fraction);
    light=mask*lamp.light*(1-distant.fraction)+.025*(1-lamp.day)*distant.fraction;
    red=litR*wall+light;
    green=litG*wall+light*(lamp.greenRatio+(.63-lamp.greenRatio)*distant.fraction);
    blue=litB*wall+light*(lamp.blueRatio+(.36-lamp.blueRatio)*distant.fraction);
  end FacadeFinish;

  model PaneFinish "Glazing with stable room lighting evaluated once per pane"
    input Real gain,phase,rangeM,rough,seconds;
    input Real widthM,heightM,v,pixelV;
    input Real litR,litG,litB,roomR,roomG,roomB,skyR,skyG,skyB;
    input Real viewCos,lightCos,reflectedUp,reflectedSun,sunUp;
    output Real red,green,blue;
  protected
    Real light,amount,through;
    Occupancy lamp(phase=phase,seconds=seconds,sunUp=sunUp);
    Blind blind(phase=phase,widthM=widthM,heightM=heightM,v=v,pixelV=pixelV);
    SurfaceDetail.Ramp distant(value=rangeM,lower=36,upper=150);
    SurfaceFinish pane(red=litR,green=litG,blue=litB,
      litRed=(roomR+blind.coverage*(blind.red-roomR))*light+through,
      litGreen=(roomG+blind.coverage*(blind.green-roomG))*light+lamp.greenRatio*through,
      litBlue=(roomB+blind.coverage*(blind.blue-roomB))*light+lamp.blueRatio*through,
      skyRed=skyR,skyGreen=skyG,skyBlue=skyB,metal=0,rough=rough,opacity=0.70,
      viewCos=viewCos,lightCos=lightCos,reflectedUp=reflectedUp,reflectedSun=reflectedSun,sunUp=sunUp);
  equation
    through=lamp.light*(1-.42*blind.coverage);
    light=gain*(0.58*lamp.day+(0.009+0.71*lamp.active)*(1-lamp.day));
    amount=1-distant.fraction;
    red=(litR+lamp.light)*distant.fraction+amount*pane.outRed;
    green=(litG+lamp.greenRatio*lamp.light)*distant.fraction+amount*pane.outGreen;
    blue=(litB+lamp.blueRatio*lamp.light)*distant.fraction+amount*pane.outBlue;
  end PaneFinish;
  annotation(Documentation(info="<html>
<p>Supply a viewing direction to <code>CitySky</code> to evaluate the background without the
street geometry. For a tree beside a building, use <code>CityTree</code> to express wind in
the local tree axes before applying sway.</p>
</html>"));
end CityFinish;
