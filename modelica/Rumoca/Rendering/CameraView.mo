// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package CameraView "View controls and projection from a local orbit to an Earth view"
  constant Real pi=atan2(0,-1);
  constant Real halfDegree=pi/360;
  constant Real pitchLimit=1.53,orbitLimit=1.565;
  constant Real localRange=2400,remoteRange=250000,maxRange=384400000;
  constant Real radius=Rumoca.Geodesy.Wgs84A_m;
  constant Real polarRatio=1-Rumoca.Geodesy.Wgs84Flattening;

  model Waterline "Fine vertical control within a metre of the sampled surface"
    input Real eye,surface;
    output Real height;
  protected
    Real offset,fraction;
  equation
    offset=eye-surface;
    fraction=min(1,abs(offset));
    height=surface+offset*fraction^3*(4-3*fraction);
  end Waterline;

  partial model LevelMount "Vertical reference and lens of the level coastal cameras"
    output Real upE,upN,upU,field;
  equation
    upE=0;
    upN=0;
    upU=1;
    field=52;
  end LevelMount;

  model ShoreMount "Surveyed eye and aim in the island frame, translated with water level"
    extends LevelMount;
    input Real east,north,x,y,z,tx,ty,tz,tide,wave,tidal,floating;
    output Real eyeE,eyeN,eyeU,aimE,aimN,aimU,distance;
  protected
    Real lift;
  equation
    lift=noEvent(if floating>0 then wave else if tidal>0 then tide else 0);
    eyeE=east+x;
    eyeN=north+y;
    eyeU=z+lift;
    aimE=east+tx;
    aimN=north+ty;
    aimU=tz+lift;
    distance=sqrt((tx-x)^2+(ty-y)^2+(tz-z)^2);
  end ShoreMount;

  model VesselMount "Level observer at the helm or aft of a sailing vessel"
    extends LevelMount;
    input Real east,north,up,yaw,helm;
    output Real eyeE,eyeN,eyeU,aimE,aimN,aimU;
  protected
    Real offset,ahead;
  equation
    offset=noEvent(if helm>0 then .18 else -7.5);
    ahead=noEvent(if helm>0 then 12 else 1.4);
    eyeE=east+offset*cos(yaw);
    eyeN=north+offset*sin(yaw);
    eyeU=up+noEvent(if helm>0 then 1.75 else 3.4);
    aimE=east+ahead*cos(yaw);
    aimN=north+ahead*sin(yaw);
    aimU=up+noEvent(if helm>0 then 1.75 else .95);
  end VesselMount;

  model LinkMount "A walking rig supplies a row-major link rotation in its own horizontal frame"
    input Real east,north,height,heading,bx,by,bz;
    input Real r11,r12,r13,r21,r22,r23,r31,r32,r33;
    input Real ox,oy,oz,fx,fy,fz,ux,uy,uz;
    input Real orbital,dx,dy,dz,fieldDegrees;
    output Real eyeE,eyeN,eyeU,aimE,aimN,aimU,upE,upN,upU,field;
  protected
    Real c,s,x,y,z,tx,ty,tz,vx,vy;
  equation
    c=cos(heading);
    s=sin(heading);
    // The orbit follows the link centre but the boom stays relative to the root.
    x=bx+r11*ox+r12*oy+r13*oz+noEvent(if orbital>0 then dx else 0);
    y=by+r21*ox+r22*oy+r23*oz+noEvent(if orbital>0 then dy else 0);
    z=bz+r31*ox+r32*oy+r33*oz+noEvent(if orbital>0 then dz else 0);
    tx=east+c*x-s*y;
    ty=north+s*x+c*y;
    tz=height+z;
    eyeE=tx+noEvent(if orbital>0 then c*fx-s*fy else 0);
    eyeN=ty+noEvent(if orbital>0 then s*fx+c*fy else 0);
    eyeU=tz+noEvent(if orbital>0 then fz else 0);
    vx=r11*fx+r12*fy+r13*fz;
    vy=r21*fx+r22*fy+r23*fz;
    aimE=tx+noEvent(if orbital>0 then 0 else c*vx-s*vy);
    aimN=ty+noEvent(if orbital>0 then 0 else s*vx+c*vy);
    aimU=tz+noEvent(if orbital>0 then 0 else r31*fx+r32*fy+r33*fz);
    upE=noEvent(if orbital>0 then ux else c*(r11*ux+r12*uy+r13*uz)-s*(r21*ux+r22*uy+r23*uz));
    upN=noEvent(if orbital>0 then uy else s*(r11*ux+r12*uy+r13*uz)+c*(r21*ux+r22*uy+r23*uz));
    upU=noEvent(if orbital>0 then uz else r31*ux+r32*uy+r33*uz);
    field=fieldDegrees;
  end LinkMount;

  model Placement "Follow, onboard and overview mounts for a catalog placement"
    input Real distance,height,angle,tilt,hasHeight,hasAngle,hasTilt,walker;
    output Real range,lift,azimuth,elevation,minimum,maximum,nearPlane,farPlane,field,seat;
    output Real duelRange,duelMinimum,duelField,inspectionRadius;
  equation
    range=noEvent(if distance>0 then distance else 9);
    lift=noEvent(if hasHeight>0 then height else .7);
    azimuth=noEvent(if hasAngle>0 then angle else 2.48) "From forward toward port";
    elevation=noEvent(if hasTilt>0 then tilt else .28);
    minimum=max(.035,range*.15);
    maximum=900;
    nearPlane=min(.08,range*.018);
    farPlane=24000;
    field=48;
    seat=noEvent(if walker>0 then 1.61 else max(.07,lift));
    duelRange=39;
    duelMinimum=16;
    duelField=40;
    inspectionRadius=range*.32;
  end Placement;

  model Preset "Restore a catalog view relative to the subject heading or a fixed seat"
    input Real heading,firstPerson,attached,overview,azimuth,elevation,distance;
    output Real angle,tilt,range,yaw;
  equation
    angle=noEvent(if firstPerson>0 then pi elseif overview>0 then pi else azimuth);
    tilt=noEvent(if firstPerson>0 then 0 elseif overview>0 then 1.35 else elevation);
    range=noEvent(if overview>0 and firstPerson<=0 then max(distance*5,10) else distance);
    yaw=noEvent(if firstPerson>0 and attached>0 then 0 else heading+pi/2+angle)
      "Camera boom from the south axis. A fixed seat already follows its attachment";
  end Preset;

  model Adjustment "Route input to the lens, gaze or boom according to the active mount"
    input Real tracked,waterline,relative,locked,detached;
    output Real pitchLook,yawLook,lens,panLocal,panEnabled,freeMove;
  equation
    pitchLook=noEvent(if tracked>0 or waterline>0 then 1 else 0);
    yawLook=noEvent(if tracked>0 then 1 else 0);
    lens=noEvent(if detached<=0 and (tracked>0 or relative>0) then 1 else 0);
    panLocal=noEvent(if tracked>0 and detached<=0 then 1 else 0);
    panEnabled=noEvent(if locked>0 then 0 else 1);
    freeMove=noEvent(if detached>0 then 1 else 0);
  end Adjustment;

  model Selection "Zero-based view choice. A negative slot is absent, direction zero preserves selection"
    input Real count,current,direction,prior,terminal,exterior;
    output Real selected,saved,changed,canCycle;
  protected
    Real first,initialSlot,stepSlot,entering,leaving;
  equation
    canCycle=noEvent(if count>1 then 1 else 0);
    first=noEvent(if direction<0 then count-1 else 0);
    initialSlot=noEvent(if current>=0 and current<count then current else first);
    stepSlot=noEvent(if current<0 or current>=count or canCycle<=0 or abs(direction)<.5 then initialSlot
      elseif direction<0 then (if current<=0 then count-1 else current-1)
      elseif current+1>=count then 0 else current+1);
    entering=noEvent(if terminal>0 and prior<0 and exterior>=0 and exterior<count then 1 else 0);
    leaving=noEvent(if terminal<=0 and prior>=0 and prior<count then 1 else 0);
    selected=noEvent(if count<=0 then -1 elseif entering>0 then exterior elseif leaving>0 then prior else stepSlot);
    saved=noEvent(if entering>0 then current elseif leaving>0 then -1 else prior);
    changed=entering+leaving "Reset the mount only when entering or leaving the forced exterior view";
  end Selection;

  model Motion "Motion along the observer axes. A walking observer turns before translating"
    input Real right,up,backward,turn,elapsed,fast,walking;
    output Real dx,dy,dz,yaw;
  protected
    Real step,speed,travel;
  equation
    step=noEvent(if walking>0 then min(.1,elapsed) else elapsed);
    speed=noEvent(if walking>0 then 8 elseif fast>0 then 24 else 4);
    travel=step*speed/sqrt(max(1,right^2+up^2+backward^2));
    dx=right*travel;
    dy=up*travel;
    dz=backward*travel;
    yaw=turn*step*1.9;
  end Motion;

  model Clearance "Resolve the observer against terrain and cancel the blocked part of a drag"
    input Real eye,surface,clearance,detached;
    output Real height,lift;
  equation
    height=max(eye,surface+noEvent(if detached>0 then .2 else clearance));
    lift=height-eye;
  end Clearance;

  model Pan "Translate screen displacements in the observer's plane"
    input Real x,y,scale;
    output Real right,up;
  equation
    right=-x*scale;
    up=y*scale;
  end Pan;

  model Shortcut "Do not steal typing, dialog navigation, modifiers or activation keys"
    input Real modifiers,focus,controls,dialog,button,letterOrDigit;
    output Real accepted;
  equation
    accepted=noEvent(if modifiers<=0 and (focus<=0 or
      (controls>0 and dialog<=0 and button>0 and letterOrDigit>0)) then 1 else 0);
  end Shortcut;

  model FramePair "Present committed samples one solve interval apart, absorbing modest arrival jitter"
    input Real earlier,later,nowMs,sentMs,previousDueMs,hasDeadline;
    output Real durationMs,dueMs;
  protected
    Real received,startMs;
  equation
    durationMs=1000*(later-earlier);
    received=min(nowMs,sentMs);
    startMs=noEvent(if hasDeadline>0 and nowMs-previousDueMs<durationMs then
      min(received,previousDueMs) else received);
    dueMs=startMs+durationMs;
  end FramePair;

  model FrameBlend "Interpolation over the completed interval never extrapolates"
    input Real durationMs,dueMs,nowMs;
    output Real interpolating,fraction;
  equation
    interpolating=noEvent(if durationMs>0 and dueMs>nowMs then 1 else 0);
    fraction=min(1,max(0,1-(dueMs-nowMs)/max(1e-12,durationMs)));
  end FrameBlend;

  model Gesture "Screen-pixel or arrow displacement and scroll in pixel, line, page or desktop units"
    input Real x,y,keyboard,scroll,unitMode,height;
    output Real panX,panY,turnX,turnY,scale,lookUp,maxTilt,defaultMinTilt,clearance;
  protected
    Real step,pixels;
  equation
    step=noEvent(if keyboard>0 then 20 else 1);
    panX=x*step;
    panY=y*step;
    turnX=panX*.008;
    turnY=panY*noEvent(if unitMode>2.5 then .006 else .008);
    pixels=noEvent(if unitMode>2.5 then -120 elseif unitMode>1.5 then height elseif unitMode>.5 then 16 else 1);
    scale=exp(min(60,max(-60,scroll*pixels*.001))) "Keep extreme wheel bursts finite on single-precision hosts";
    lookUp=pitchLimit;
    maxTilt=orbitLimit;
    defaultMinTilt=-1.45;
    clearance=.2;
  end Gesture;

  model Rotate "A first-person or waterline mount moves the gaze instead of the boom"
    input Real heading,elevation,dx,dy,look,minTilt,maxTilt;
    output Real yaw,pitch;
  equation
    yaw=heading-dx;
    pitch=noEvent(if look>0 then min(pitchLimit,max(-pitchLimit,elevation-dy))
      else min(maxTilt,max(minTilt,elevation+dy)));
  end Rotate;

  model Aim "Yaw about the mount up axis, then pitch about the camera's own right axis"
    input Real qx,qy,qz,qw,ux,uy,uz,yaw,delta;
    output Real x,y,z,w;
  protected
    Real s,c,ax,ay,az,aw,vertical,pitch,change,sp,cp;
  equation
    s=sin(yaw/2);
    c=cos(yaw/2);
    ax=c*qx+s*(ux*qw+uy*qz-uz*qy);
    ay=c*qy+s*(uy*qw+uz*qx-ux*qz);
    az=c*qz+s*(uz*qw+ux*qy-uy*qx);
    aw=c*qw-s*(ux*qx+uy*qy+uz*qz);
    vertical=-2*(ux*(ax*az+aw*ay)+uy*(ay*az-aw*ax))-uz*(1-2*(ax^2+ay^2));
    pitch=asin(min(1,max(-1,vertical)));
    change=noEvent(if abs(delta)>0 then min(1.56,max(-1.56,pitch+delta))-pitch else 0);
    sp=sin(change/2);
    cp=cos(change/2);
    x=cp*ax+sp*aw;
    y=cp*ay+sp*az;
    z=cp*az-sp*ay;
    w=cp*aw-sp*ax;
  end Aim;

  model Zoom "Advance a boom or lens within the range offered by its mount"
    input Real scale,distance,minimum,maximum,zoom,span;
    output Real range,level,travel;
  equation
    range=min(maximum,max(minimum,distance*scale));
    level=min(2.5,max(.2,zoom*scale));
    travel=span*(scale-1);
  end Zoom;

  model Framing "Fit an orbit to the narrower axis and retain a tracked subject's apparent height"
    input Real fov,aspect,portrait,framingHeight,range,nearDistance;
    output Real vertical,clearance;
  protected
    Real fit,angle;
  equation
    fit=noEvent(if portrait>0 and aspect<1 then min(100,
      atan2(sin(fov*halfDegree),aspect*cos(fov*halfDegree))/halfDegree) else fov);
    angle=atan2(.5*framingHeight,max(0,range))/halfDegree;
    vertical=noEvent(if framingHeight<0 then fit else min(fit,max(.75,angle)));
    clearance=max(.15,nearDistance*1.6);
  end Framing;

  model Lens "Limit rectilinear magnification in both dimensions without narrowing the authored field"
    input Real fov,aspect,zoom,range,height;
    output Real level,vertical,panScale;
  protected
    Real tangent,widest;
  equation
    tangent=sin(fov*halfDegree)/cos(fov*halfDegree);
    widest=min(sin(74*halfDegree)/cos(74*halfDegree),
      sin(106*halfDegree)/(cos(106*halfDegree)*max(1e-9,aspect)));
    level=min(zoom,max(1,widest/max(1e-9,tangent)));
    vertical=noEvent(if abs(zoom-1)>0 then atan2(level*tangent,1)/halfDegree else fov);
    panScale=2*range*tangent/max(1,height);
  end Lens;

  model Tracking "Resolve the mount point and both view axes in the same tracked frame"
    input Real ax,ay,az,qx,qy,qz,qw,level;
    input Real offsetX,offsetY,offsetZ,forwardX,forwardY,forwardZ,upX,upY,upZ;
    output Real ox,oy,oz,fx,fy,fz,ux,uy,uz;
  protected
    Real east,north,horizontal,headingCos,headingSin;
    Real xx,xy,xz,yx,yy,yz,zx,zy,zz;
  equation
    // A level orbit follows horizontal bearing alone. Through vertical flight use east.
    east=1-2*(qy^2+qz^2);
    north=2*(qw*qy-qx*qz);
    horizontal=sqrt(east^2+north^2);
    headingCos=noEvent(if horizontal>1e-5 then east/max(1e-5,horizontal) else 1);
    headingSin=noEvent(if horizontal>1e-5 then north/max(1e-5,horizontal) else 0);
    xx=noEvent(if level>0 then headingCos else east);
    xy=noEvent(if level>0 then -headingSin else 2*(qx*qy-qw*qz));
    xz=noEvent(if level>0 then 0 else 2*(qx*qz+qw*qy));
    yx=noEvent(if level>0 then 0 else 2*(qx*qy+qw*qz));
    yy=noEvent(if level>0 then 0 else 1-2*(qx^2+qz^2));
    yz=noEvent(if level>0 then 1 else 2*(qy*qz-qw*qx));
    zx=noEvent(if level>0 then -headingSin else -north);
    zy=noEvent(if level>0 then -headingCos else 2*(qy*qz+qw*qx));
    zz=noEvent(if level>0 then 0 else 1-2*(qx^2+qy^2));
    ox=ax+xx*offsetX+xy*offsetY+xz*offsetZ;
    oy=ay+yx*offsetX+yy*offsetY+yz*offsetZ;
    oz=az+zx*offsetX+zy*offsetY+zz*offsetZ;
    fx=xx*forwardX+xy*forwardY+xz*forwardZ;
    fy=yx*forwardX+yy*forwardY+yz*forwardZ;
    fz=zx*forwardX+zy*forwardY+zz*forwardZ;
    ux=xx*upX+xy*upY+xz*upZ;
    uy=yx*upX+yy*upY+yz*upZ;
    uz=zx*upX+zy*upY+zz*upZ;
  end Tracking;

  model Eye "Apply the boom in its mount frame. Aim before any final eye-height correction"
    input Real ox,oy,oz,fx,fy,fz,ux,uy,uz,along,across,lift;
    output Real x,y,z;
  equation
    x=ox+fx*along+(uy*fz-uz*fy)*across+ux*lift;
    y=oy+fy*along+(uz*fx-ux*fz)*across+uy*lift;
    z=oz+fz*along+(ux*fy-uy*fx)*across+uz*lift;
  end Eye;

  model Orbit "Preserve the boom radius at ground contact and continue the upward gaze"
    input Real distance,angle,tilt,lift,ceiling,clampFloor,surface,upAxis,origin,pan,yaw;
    output Real along,across,up,requested,correction,minimumHeight;
  protected
    Real pitch,horizontal,minimum;
  equation
    requested=tilt+(ceiling-tilt)*lift/(pi/2);
    minimumHeight=surface-pan;
    minimum=asin(min(0,max(-1,(surface-origin-pan)/max(distance,1e-12))));
    pitch=noEvent(if clampFloor>0 and upAxis>.9999 and distance>0 then max(requested,minimum) else requested);
    horizontal=distance*cos(pitch);
    along=horizontal*cos(angle+yaw);
    across=horizontal*sin(angle+yaw);
    up=distance*sin(pitch);
    correction=pitch-requested;
  end Orbit;

  model Reflection "Mirror a world camera about a horizontal surface in its local height axis"
    input Real surfaceZ,eyeZ,aimZ,upZ;
    output Real eye,aim,vertical,probeRadius;
  equation
    eye=2*surfaceZ-eyeZ;
    aim=2*surfaceZ-aimZ;
    vertical=-upZ;
    probeRadius=3 "Probe below nearby hulls when clipping a crest";
  end Reflection;

  model Capture "Allocate the reflected and transmitted images at the requested scale"
    input Real width,height,scale,compact;
    output Real enabled,columns,rows,throughColumns,throughRows;
  protected
    Real detail,w,h;
  equation
    enabled=noEvent(if scale>0 then 1 else 0);
    detail=noEvent(if compact>0 then .75 else 1);
    w=noEvent(if width<0 then 512 else width);
    h=noEvent(if height<0 then 320 else height);
    columns=max(1,noEvent(floor(.5+w*scale*detail)));
    rows=max(1,noEvent(floor(.5+h*scale*detail)));
    throughColumns=max(320*detail,columns);
    throughRows=max(200*detail,rows);
  end Capture;

  model Transmission "Raise refraction resolution when the eye is near a housing"
    input Real viewportWidth,viewportHeight,baseWidth,baseHeight,nearest;
    output Real closeHousing,columns,rows;
  protected
    Real scale;
  equation
    closeHousing=noEvent(if nearest<16 then 1 else 0);
    scale=closeHousing*min(1,768/max(1,max(viewportWidth,viewportHeight)));
    columns=max(baseWidth,noEvent(floor(.5+scale*viewportWidth)));
    rows=max(baseHeight,noEvent(floor(.5+scale*viewportHeight)));
  end Transmission;

  model WaveClip "Keep the lowest local waterline when clipping reflected objects"
    input Real center,east,west,north,south;
    output Real plane;
  equation
    plane=.035-min(center,min(min(east,west),min(north,south)));
  end WaveClip;

  model ObliqueClip "Replace the near row of a perspective projection at a reflected water plane"
    input Real planeDistance,cornerDistance,x,y,z,w;
    output Real valid,rx,ry,rz,rw;
  protected
    Real factor;
  equation
    valid=noEvent(if planeDistance<0 and cornerDistance>1e-6 then 1 else 0);
    factor=2/max(1e-6,cornerDistance);
    rx=x*factor;
    ry=y*factor;
    rz=z*factor+1;
    rw=w*factor;
  end ObliqueClip;

  model Depth "Signed camera-space depth of a world point"
    input Real mx,my,mz,translation,x,y,z;
    output Real depth;
  equation
    depth=mx*x+my*y+mz*z+translation;
  end Depth;

  model Glass "Rear surface texture orientation, resolution and refresh period"
    input Real width,height,x,y;
    output Real u,v,columns,rows,intervalMs;
  equation
    u=.5-x/max(1e-12,width);
    v=.5+y/max(1e-12,height);
    columns=384;
    rows=max(48,noEvent(floor(.5+columns*height/max(1e-12,width))));
    intervalMs=1000/24;
  end Glass;

  model Mirror "Off-axis viewing frustum through the edges of an oriented vehicle mirror"
    input Real depth,x,y,width,height,scaleX,scaleY,farPlane;
    output Real visible,shift,nearDistance,farDistance,left,right,top,bottom;
  protected
    Real distance,halfWidth,halfHeight,projection;
  equation
    distance=-depth;
    visible=noEvent(if distance>.01 then 1 else 0);
    shift=-2*distance;
    nearDistance=distance+.001;
    farDistance=min(farPlane,180);
    projection=nearDistance/max(.01,distance);
    halfWidth=.5*width*scaleX;
    halfHeight=.5*height*scaleY;
    left=(x-halfWidth)*projection;
    right=(x+halfWidth)*projection;
    top=(y+halfHeight)*projection;
    bottom=(y-halfHeight)*projection;
  end Mirror;

  model WorldZoom "Local scene radius, imagery prefetch, blend and regional navigation threshold"
    input Real distance,home;
    output Real minimum,initialRange,maximum,remoteMinimum,range,localDistance,opacity,prepare,regional;
    output Real earthRadius,polar,overview,dragScale;
  protected
    Real fade;
  equation
    minimum=38;
    initialRange=115;
    maximum=maxRange;
    remoteMinimum=remoteRange;
    range=noEvent(if home>0 then distance else max(distance,remoteRange));
    localDistance=min(range,localRange);
    fade=min(1,max(0,(range-650)/(localRange-650)));
    opacity=fade*fade*(3-2*fade);
    prepare=noEvent(if range>300 then 1 else 0);
    regional=noEvent(if range>=remoteRange then 1 else 0);
    overview=min(maxRange,max(minimum,distance));
    dragScale=min(3,distance/radius)*.0016;
    earthRadius=radius;
    polar=polarRatio;
  end WorldZoom;

  model WorldFocus "Express the local eye direction relative to its target in ENU"
    input Real east,north,up;
    output Real bearing,tilt,heading;
  protected
    Real horizontal;
  equation
    horizontal=sqrt(east^2+north^2);
    bearing=noEvent(if horizontal>0 then atan2(north,east) else 0);
    tilt=max(.06,atan2(up,horizontal));
    heading=noEvent(if horizontal>1e-5 then bearing else 0) "Avoid yaw jumps through a vertical forward axis";
  end WorldFocus;

  model WorldOrbit "Ease to a nearly overhead orbit at high altitude"
    input Real distance,bearing,tilt;
    output Real east,north,up;
  protected
    Real t,pitch,horizontal;
  equation
    t=min(1,max(0,log(max(distance,1)/450)/log(10000000/450)));
    pitch=tilt+(orbitLimit-tilt)*t*t*(3-2*t);
    horizontal=distance*cos(pitch);
    east=horizontal*cos(bearing);
    north=horizontal*sin(bearing);
    up=distance*sin(pitch);
  end WorldOrbit;

  model WorldLens "Keep the Earth visible at lunar distances"
    input Real fov,distance,aspect;
    output Real vertical,horizontal;
  equation
    vertical=min(sin(fov*halfDegree)/cos(fov*halfDegree),max(.03,11000000/max(1,distance)));
    horizontal=vertical*aspect;
  end WorldLens;

  model WorldFrame "WGS84 tangent axes and origin in equatorial radii for the camera"
    input Real latitude,longitude "Radians";
    output Real ex,ey,nx,ny,nz,ux,uy,uz,ox,oy,oz;
  protected
    Real prime;
  equation
    ex=-sin(longitude);
    ey=cos(longitude);
    nx=-sin(latitude)*ey;
    ny=sin(latitude)*ex;
    nz=cos(latitude);
    ux=nz*ey;
    uy=-nz*ex;
    uz=sin(latitude);
    prime=1/sqrt(1-Rumoca.Geodesy.Wgs84EccentricitySquared*uz^2);
    ox=prime*ux;
    oy=prime*uy;
    oz=prime*uz*polarRatio^2;
  end WorldFrame;

  model WorldEye "ECEF eye and offset from the surface of the polar-scaled ellipsoid"
    input Real ox,oy,oz,dx,dy,dz;
    output Real x,y,z,squaredOffset;
  equation
    x=ox+dx/radius;
    y=oy+dy/radius;
    z=oz+dz/radius;
    squaredOffset=x^2+y^2+(z/polarRatio)^2-1;
  end WorldEye;
  model Pointer "Viewport to perspective ray in camera coordinates"
    input Real x,y,width,height,tangent,aspect;
    output Real right,up;
  equation
    right=(2*x-width)*tangent*aspect/max(1,width);
    up=(height-2*y)*tangent/max(1,height);
  end Pointer;

  model SurfaceHit "Local interaction plane or nearest forward hit on the normalized ellipsoid"
    input Real regional,z,dz,center,radiusSquared;
    output Real distance;
  protected
    Real square,chord,localDistance,regionalDistance;
  equation
    square=1-(radiusSquared-center^2);
    chord=sqrt(max(0,square));
    regionalDistance=noEvent(if square<0 then -1 elseif center>=chord then center-chord else center+chord);
    localDistance=noEvent(if abs(dz)>0 then (2-z)/dz else -1);
    distance=noEvent(if regional>0 then regionalDistance else localDistance);
  end SurfaceHit;

  model WorldDirection "Rotate a regional anchor and snap back to the home frame near the site"
    input Real nx,ny,nz,siteLatitude,siteLongitude;
    output Real latitude,longitude,atHome;
  equation
    latitude=asin(min(1,max(-1,nz)))*180/pi;
    longitude=atan2(ny,nx)*180/pi;
    atHome=noEvent(if (latitude-siteLatitude)^2+(longitude-siteLongitude)^2<.05^2 then 1 else 0);
  end WorldDirection;

  model LocalTarget "Constrain dragging to the local island"
    input Real length;
    output Real scale;
  equation
    scale=55/max(55,length);
  end LocalTarget;
  annotation(Documentation(info="<html>
<p><code>Waterline</code> eases camera motion within a metre of the surface. An eye offset of
0.5 m gives a displayed offset of 0.15625 m. Offsets of one metre or more in either direction
pass through unchanged.</p>
</html>"));
end CameraView;
