// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
package SwimmerFrame "World-space dual of Rumoca.Marine.Wildlife.skinFrames"
  model Packet "Shared solver observations in wire order"
    parameter String outputs[15]={"state","whale","breathAge","swimmerState","wetSections",
      "impact","fish","guidanceMemory","whaleSources","sharkSources","sharkFin",
      "sharkTrunkFlex","sharkBankState","swimReserve","whaleShapeFrames"};
  end Packet;
  model WakeLayout "Sampling geometry of the two SwimmerWake instances"
    parameter Integer size=64;
    parameter Real cell[2]={.42,.20};
    parameter Real interval=.1, sharkLength=4.8;
    annotation(Documentation(info="<html><p>Whale and shark patches use the same number of cells and different physical resolutions. Each animal retains two consecutive patches, sampled at their own world origins. The shark length sets the scale of the contact mesh in metres.</p></html>"));
  end WakeLayout;

  model WakeFrame "Start a new history after a change of animal, rewind or gap"
    input Real lastTime,stamp,sameAnimal,x,y,priorX,priorY;
    output Real restart,deltaX,deltaY;
  protected
    Real moving;
  equation
    restart=if noEvent(sameAnimal<.5 or stamp<=lastTime or stamp-lastTime>.6) then 1 else 0;
    moving=if noEvent(restart<.5 and (x-priorX)^2+(y-priorY)^2<2.25) then 1 else 0;
    deltaX=moving*(x-priorX);
    deltaY=moving*(y-priorY);
  end WakeFrame;

  model WakeRegion "World coordinates of the first texel centre and extent of a square patch"
    input Real centerEast,centerNorth,size,cell,active;
    output Real east,north,width;
  equation
    east=centerEast-(size-1)*cell/2;
    north=centerNorth-(size-1)*cell/2;
    width=if noEvent(active>0) then size*cell else 0;
  end WakeRegion;

  model WakeRange "Reject hulls beyond the patch and its outermost sampling station"
    input Real east,north,x,y,width;
    output Real nearHull;
  protected
    constant Real reach=5 "Enclose the outermost panel of the cruiser and both sailing hulls";
  equation
    nearHull=if noEvent(width>0 and max(abs(east-x),abs(north-y))<width/2+reach) then 1 else 0;
  end WakeRange;

  model WakePanel "Sample a sailing hull at the same panel centres as Ocean.Sailboat"
    input Real east,north,heading,heel,pitch,spacing,side,aft,forward;
    output Real x,y;
  protected
    Real offset,along,across;
  equation
    offset=(1-2*side)*spacing;
    across=offset*cos(heel);
    along=.5*(aft+forward)*cos(pitch)+offset*sin(heel)*sin(pitch);
    x=east+cos(heading)*along-sin(heading)*across;
    y=north+sin(heading)*along+cos(heading)*across;
  end WakePanel;

  model WakeAxes "Forward and port offsets for the centre slope measurement"
    input Real x,y,heading;
    output Real bowX,bowY,sternX,sternY,portX,portY,starboardX,starboardY;
  protected
    Real dx,dy;
  equation
    dx=.25*cos(heading);
    dy=.25*sin(heading);
    bowX=x+dx;
    bowY=y+dy;
    sternX=x-dx;
    sternY=y-dy;
    portX=x-dy;
    portY=y+dx;
    starboardX=x+dy;
    starboardY=y-dx;
  end WakeAxes;

  model WakeSlope "Two centred slopes at the hull origin"
    input Real bow,stern,port,starboard;
    output Real forward,left;
  equation
    forward=(bow-stern)/.5;
    left=(port-starboard)/.5;
  end WakeSlope;

  model Joint "Zero-based survey joints. Tail angles are absolute. Fins and forebody hang from the trunk."
    input Real index,angle,prior,provided;
    output Real parent,yaw,pitch;
  protected
    Real incidence;
  equation
    // As in skinFrames, an omitted starboard incidence follows the port fin.
    incidence=noEvent(if index>3 and index<=4 and provided<.5 then prior else angle);
    parent=noEvent(if index<3 then index else 0);
    yaw=noEvent(if index<3 then angle-prior elseif index>4 then angle else 0);
    pitch=noEvent(if index>=3 and index<=4 then -incidence else 0);
  end Joint;

  model Extent "Extend the neutral-body avoidance envelope with one surveyed convex piece"
    input Real extentX,extentY,extentZ,x,y,z,ex,ey,ez;
    output Real forward,left,vertical;
  equation
    forward=max(extentX,max(abs(x),abs(ex)));
    left=max(extentY,max(abs(y),abs(ey)));
    vertical=max(extentZ,max(abs(z),abs(ez)));
  end Extent;

  model Row "One row of parent times rotation about an anatomical pivot"
    input Real a,b,c,origin,x,y,z,yaw,pitch;
    output Real u,v,w,shift;
  protected
    Real cy,sy,cp,sp;
  equation
    cy=cos(yaw);
    sy=sin(yaw);
    cp=cos(pitch);
    sp=sin(pitch);
    u=a*cy*cp+b*sy*cp-c*sp;
    v=-a*sy+b*cy;
    w=a*cy*sp+b*sy*sp+c*cp;
    shift=origin+(a*(x-(cy*cp*x-sy*y+cy*sp*z))
        +b*(y-(sy*cp*x+cy*y+sy*sp*z))+c*(z-(-sp*x+cp*z)));
  end Row;

  model Bounds "Support interval of an oriented box on a world axis"
    input Real a,b,c,origin,x,y,z,ex,ey,ez;
    output Real lo,hi;
  protected
    Real dx,dy,dz,center,r;
  equation
    dx=(ex-x)*.5;
    dy=(ey-y)*.5;
    dz=(ez-z)*.5;
    center=origin+(a*(x+dx)+b*(y+dy)+c*(z+dz));
    r=abs(a)*dx+abs(b)*dy+abs(c)*dz;
    lo=center-r;
    hi=center+r;
  end Bounds;

  model Overlap
    input Real v,t,dt,lo,hi,lower,upper;
    output Real active;
  equation
    active=noEvent(if lo+min(t*v,(t+dt)*v)<=upper and hi+max(t*v,(t+dt)*v)>=lower then 1 else 0);
  end Overlap;

  model Vertex "Moving point, vector or normal in one world axis"
    input Real a,b,c,x,y,z,origin,v,t;
    output Real value;
  equation
    value=(origin+t*v)+(a*x+b*y+c*z);
  end Vertex;

  model Relative "Transform both ends of a segment to the translating joint frame"
    input Real a,b,c,ox,oy,oz,x,y,z,ex,ey,ez,vx,vy,vz,t,dt;
    output Real start,direction;
  equation
    start=a*(x-ox-t*vx)+b*(y-oy-t*vy)+c*(z-oz-t*vz);
    direction=a*(ex-x-dt*vx)+b*(ey-y-dt*vy)+c*(ez-z-dt*vz);
  end Relative;

  model Sweep "Bounds of a swept sphere"
    input Real x,y,radius;
    output Real lo,hi;
  equation
    lo=min(x,y)-radius;
    hi=max(x,y)+radius;
  end Sweep;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.SwimmerFrame.Joint\">Joint</a>
interprets the survey's zero-based joints. Tail angles are absolute while fin
rotations follow the trunk. Use
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.SwimmerFrame.Bounds\">Bounds</a> to
project an oriented box onto a world axis.</p>
<p>When comparing wake samples, check
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.SwimmerFrame.WakeFrame\">WakeFrame</a>
for a restart. It discards history after an animal change, a nonincreasing timestamp
or a gap longer than 0.6 s.</p>
</html>"));
end SwimmerFrame;
