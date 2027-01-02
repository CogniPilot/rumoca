// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
package FishView "Fish finder calibration and the fitted three-sphere contact model"
  constant Real maxRange=15 "Slant range in metres";
  constant Real azimuth=.7854,elevation=.3491 "Finder half angles in radians";
  constant Real radius=114 "Pixels at maximum range";

  model Scope "Head-up plan and nose-right elevation views of one ping"
    input Real side;
    output Real x,y,angle,rotation,beamX,beamY,near,middle,far,metres,width,height,rx,ry,turn;
    output Real arcStart,portY,labelX,labelY,scaleX,scaleY,packet;
  equation
    x=noEvent(if side>.5 then 169 else 80);
    y=noEvent(if side>.5 then 79 else 133);
    angle=noEvent(if side>.5 then elevation else azimuth);
    rotation=noEvent(if side>.5 then 0 else -1.5707963267948966);
    beamX=radius*cos(angle);
    beamY=radius*sin(angle);
    portY=-beamY;
    arcStart=-angle;
    labelX=noEvent(if side>.5 then 171 else 8);
    labelY=15;
    scaleX=width-39;
    scaleY=height-10;
    packet=4;
    near=radius/3;
    middle=2*radius/3;
    far=radius;
    metres=maxRange;
    width=320;
    height=140;
    rx=1.6;
    ry=2.2;
    turn=6.283185307179586;
  end Scope;

  model Echo "Receive one range, bearing, elevation, strength packet from FeedingGround"
    input Real side,range,bearing,inclination,strength,restock,clock;
    output Real ahead,offset,opacity,visible;
  protected
    Real r;
  equation
    r=range*(radius/maxRange);
    ahead=r*cos(bearing)*cos(inclination);
    offset=noEvent(if side>.5 then -r*sin(inclination) else -r*sin(bearing)*cos(inclination));
    opacity=.30+.70*strength;
    visible=noEvent(if strength>0 and restock<=clock then 1 else 0);
  end Echo;

  model Scale
    input Real index;
    output Real scale;
  equation
    scale=.68+.4*abs(sin(index));
  end Scale;

  model Body
    input Real center,span,size,scale;
    output Real x,arm,r;
  equation
    x=center*scale;
    arm=span*scale;
    r=size*scale;
  end Body;

  model Sphere
    input Real east,north,yaw,center,span,index;
    output Real x,y;
  protected
    Real offset;
  equation
    offset=center+index*span;
    x=east+offset*cos(yaw);
    y=north+offset*sin(yaw);
  end Sphere;
  annotation(Documentation(info="<html>
<p>For one fish-finder sample,
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.FishView.Echo\">Echo</a> takes slant
range in metres and bearing and inclination in radians. The plan view uses bearing for
lateral displacement. The elevation view uses inclination instead.</p>
<p><a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.FishView.Scope\">Scope</a> places the
outer arc at 114 pixels for 15 m. An echo straight ahead at 7.5 m with zero
inclination therefore projects 57 pixels forward in either view.</p>
</html>"));
end FishView;
