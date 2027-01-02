// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package CruiserRig "Visible hardware and inflow driven by the twin sterndrive and compartment reports"
  model Downlight "Associate a submerged fitting with its panel and optical cone"
    input Real x,y,starboard,port;
    output Real panel,flood,intensity,range_m;
  equation
    panel=(if noEvent(x< -1.4) then 0.0 else if noEvent(x<.95) then 1.0 else 2.0)
      +(if noEvent(y>0) then 0.0 else 3.0);
    flood=if noEvent(y>0) then port else starboard;
    intensity=62+60*flood;
    range_m=11+11*flood;
  end Downlight;

  model Helm "Mechanical stops on the wheel and independent throttle quadrants"
    input Real rudder,portCommand,starboardCommand;
    output Real wheel,port,starboard;
  protected
    constant Real degree=3.141592653589793/180;
  equation
    wheel=min(1,max(-1,-rudder/.52))*150*degree;
    port=(28-32*min(1,max(-1,portCommand)))*degree;
    starboard=(28-32*min(1,max(-1,starboardCommand)))*degree;
  end Helm;

  model Drive "Advance each shaft independently from its reported revolutions per minute"
    input Real previous,elapsed,rpm,hand,tabDegrees;
    output Real angle,tab;
  protected
    Real turns;
    constant Real turn=6.283185307179586;
  equation
    turns=previous/turn+hand*elapsed*rpm/60;
    angle=turn*(turns-noEvent(floor(turns)));
    tab=-turn*tabDegrees/360;
  end Drive;

  model Foil "Closed symmetric profile for the drive leg and both propellers"
    input Real index,count;
    output Real u,thickness;
  protected
    Real angle,t;
  equation
    angle=6.283185307179586*index/count;
    u=.5*(1-cos(angle));
    t=5*(.2969*sqrt(max(0,u))-.126*u-.3516*u*u+.2843*u^3-.1036*u^4);
    thickness=if noEvent(index>count/2) then -t else t;
  end Foil;

  model Blade "Radius, pitch and sweep of the two counter-rotating blade rows"
    input Real station,intervals,u,thickness,diameter,hand;
    output Real x,y,z;
  protected
    Real v,radius,r,width,beta,chord,n,theta;
  equation
    v=station/intervals;
    radius=diameter/2;
    r=radius*(.22+.78*v);
    width=radius*(.15+.97*v)*sqrt(1.012-v*v);
    beta=atan2(.94*diameter,6.283185307179586*r);
    chord=(.43-u)*width;
    n=.18*width*thickness;
    theta=hand*(-.50*v*v+(cos(beta)*chord-sin(beta)*n)/r);
    x=sin(beta)*chord+cos(beta)*n-.10*radius*v*v;
    y=r*cos(theta);
    z=r*sin(theta);
  end Blade;

  model Leg "Tapered foil stations relative to the drive shaft"
    input Real u,thickness,axleOffset,height,leading,chord,half;
    output Real x,y,z;
  equation
    x=leading-axleOffset+(.54-u)*chord;
    y=half*thickness;
    z=height;
  end Leg;

  model Breach "Limit visible inflow to a damaged panel with space inside"
    input Real area,rate,fill,level,forward,sole,water,roof;
    output Real radius,bilge,jet,opacity;
  equation
    radius=sqrt(max(0,area)/3.141592653589793);
    bilge=if noEvent(fill>.025 and (forward<.5 or level<sole)) then 1 else 0;
    jet=if noEvent(area>0 and rate>.002 and (forward<.5 or water<roof)) then 1 else 0;
    opacity=min(.82,.25+rate*8);
  end Breach;

  model Inflow "A droplet entering the breach and spreading over the inside of the hull"
    input Real index,count,clock,rate,side,originX,originZ,width;
    output Real x,y,z;
  protected
    Real phase,u;
  equation
    phase=index/count+clock*(1+rate*1.7);
    u=phase-noEvent(floor(phase));
    x=originX+sin(index*2.3)*(.022+.20*u);
    y=side*(width-.68*u);
    z=originZ+.05*u*sin(index*8.2)-.47*u*u;
  end Inflow;
  annotation(Documentation(info="<html>
<p><code>Downlight</code> chooses the port setting for positive lateral coordinates and
starboard otherwise. Compare fittings at the same longitudinal station with different side
settings to check the two light groups.</p>
</html>"));
end CruiserRig;
