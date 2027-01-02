// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package CoastCycle "Breaking-wave timing and surface displacement in the local coastal frame"
  model CrestPattern "The moving wave groups shared by the shallow-water view and the island"
    input Real x,y,clock_s,phase;
    output Real age,strength,ragged;
  protected
    Real lobe,shoal,grouped;
    SurfaceDetail.Ramp packet(value=.48*grouped+.34*lobe+.51*shoal+.19*ragged,lower=-.72,upper=.67);
  equation
    lobe=sin(.57*x+.43*y+.43*clock_s);
    shoal=sin(1.06*x-.68*y-.27*clock_s+.64*lobe);
    ragged=sin(2.53*x+1.87*y+.61*clock_s+shoal);
    grouped=sin(.19*x-.26*y+.34*clock_s+.68*lobe);
    strength=packet.fraction;
    age=phase+.21*lobe+.17*shoal+.045*ragged;
  end CrestPattern;

  model Amplitude "Root sum of squares of the swell and wind sea"
    input Real swell,wind;
    output Real amplitude;
  equation
    amplitude=sqrt(swell*swell+wind*wind);
  end Amplitude;

  model BreakingDepth "The surveyed contour and the shallow-water celerity use the same depth"
    input Real amplitude;
    output Real depth;
  equation
    depth=min(3,max(.19,2.5*amplitude));
  end BreakingDepth;

  model BoreDuration "Travel time in phase units from shallow-water celerity"
    input Real span,amplitude,waveX,waveY;
    output Real duration;
  protected
    BreakingDepth contour(amplitude=amplitude);
  equation
    duration=min(2.26,max(.78,span*sqrt(sqrt(waveX*waveX+waveY*waveY)/contour.depth)));
  end BoreDuration;

  model BoreTravel "Position along the normal from the break to still water"
    input Real phase,span,duration;
    output Real run,remaining;
  protected
    Real t;
  equation
    t=phase/duration;
    run=span*t*(1.24-.24*min(1,max(0,t)));
    remaining=span*(1-t*(1.24-.24*min(1,max(0,t))));
  end BoreTravel;

  model LipFrame "Hold the overturning phase as the crest advances"
    input Real age;
    output Real frame;
  protected
    Real t;
    SurfaceDetail.Ramp first(value=t,lower=.12,upper=.29);
    SurfaceDetail.Ramp middle(value=t,lower=.29,upper=.62);
    SurfaceDetail.Ramp last(value=t,lower=.62,upper=.88);
  equation
    t=min(1,max(0,(age+1.2)*.375));
    frame=t+.062*(first.fraction-2*middle.fraction+last.fraction);
  end LipFrame;

  model CoastalPacket "Incident swell, local wind and shore-facing direction"
    input Real x,y,nx,ny,originX,originY,swell,phase,waveX,waveY,wind,bearing,clock_s;
    output Real age,strength,ragged,facing;
  protected
    Real angle,k,windShare,fetch,exposure;
    CrestPattern packet(x=x,y=y,clock_s=clock_s,phase=atan2(cos(angle),sin(angle)));
    SurfaceDetail.Ramp orientation(value=exposure,lower=-.42,upper=.78);
  equation
    angle=phase+((x-originX)*waveX+(y-originY)*waveY);
    k=max(.001,sqrt(waveX*waveX+waveY*waveY));
    windShare=wind/max(.001,wind+swell);
    fetch=cos(bearing)*nx+sin(bearing)*ny;
    exposure=(waveX/k*nx+waveY/k*ny)*(1-windShare)+fetch*windShare;
    age=packet.age;
    strength=packet.strength;
    ragged=packet.ragged;
    facing=orientation.fraction;
  end CoastalPacket;

  model BreakerSize "Height scale of a shoaling crest before sheltering by the harbor"
    input Real amplitude,strength,facing;
    output Real size_m;
  equation
    size_m=min(.68,max(.105,.105+.64*amplitude))*(.35+.65*facing)*(.48+.68*strength);
  end BreakerSize;

  model Axis "Direction and length of the surveyed vector from the break to still water"
    input Real x,y;
    output Real nx,ny,span;
  equation
    span=max(.00001,sqrt(x*x+y*y));
    nx=x/span;
    ny=y/span;
  end Axis;

  model Profile "One wave clock for the incident surface, curling sheet and beach wash"
    input Real x,y,spanX,spanY,originX,originY,swell,phase,waveX,waveY,wind,bearing,clock_s;
    output Real nx,ny,span,amplitude,age,strength,ragged,facing,duration,run,sizeM;
  protected
    Axis contour(x=spanX,y=spanY);
    Amplitude sea(swell=swell,wind=wind);
    CoastalPacket packet(x=x,y=y,nx=contour.nx,ny=contour.ny,originX=originX,originY=originY,
      swell=swell,phase=phase,waveX=waveX,waveY=waveY,wind=wind,bearing=bearing,clock_s=clock_s);
    BoreDuration timing(span=contour.span,amplitude=sea.amplitude,waveX=waveX,waveY=waveY);
    BoreTravel travel(phase=packet.age,span=contour.span,duration=timing.duration);
    BreakerSize breaker(amplitude=sea.amplitude,strength=packet.strength,facing=packet.facing);
  equation
    nx=contour.nx;
    ny=contour.ny;
    span=contour.span;
    amplitude=sea.amplitude;
    age=packet.age;
    strength=packet.strength;
    ragged=packet.ragged;
    facing=packet.facing;
    duration=timing.duration;
    run=travel.run;
    sizeM=breaker.size_m;
  end Profile;

  model LipOrigin "Follow the launch height while the lip is airborne"
    input Real x,y,crestX,crestY,lip,frame;
    output Real launchX,launchY;
  protected
    SurfaceDetail.Ramp rise(value=frame,lower=.25,upper=.36);
    SurfaceDetail.Ramp fall(value=frame,lower=.49,upper=.59);
    Real t;
  equation
    t=lip*rise.fraction*(1-fall.fraction);
    launchX=x*(1-t)+crestX*t;
    launchY=y*(1-t)+crestY*t;
  end LipOrigin;

  model TransectUV "Address the cyclic line survey at texel centres"
    input Real x,y,cx,cy,columns;
    output Real u,v;
  equation
    u=atan2(y-cy,x-cx)/6.2831853+.5/columns;
    v=.5;
  end TransectUV;

  model ShoreBounds "Only consult the shore survey inside its footprint"
    input Real x,y,cx,cy,enabled;
    output Real dx,dy,enabledFlag;
  protected
    Real d;
  equation
    dx=x-cx;
    dy=y-cy;
    d=sqrt(dx*dx+dy*dy);
    enabledFlag=noEvent(if enabled>0 and d>=1 and d<=80 then 1 else 0);
  end ShoreBounds;

  model Transect "Project a sample onto the measured normal from breaking to still water"
    input Real dx,dy,cx,cy,startX,startY,spanX,spanY;
    output Real x,y,inland,enabledFlag;
  protected
    Axis contour(x=spanX,y=spanY);
  equation
    x=cx+startX;
    y=cy+startY;
    inland=(dx-startX)*contour.nx+(dy-startY)*contour.ny;
    enabledFlag=noEvent(if inland>=-7 and inland<=contour.span+2 then 1 else 0);
  end Transect;

  model BoreSurface "Steepening face and trough followed by a dissipating roller and setup"
    input Real age,size_m,span,duration,inland,run;
    output Real height;
  protected
    SurfaceDetail.Ramp tilt(value=age,lower=-.74,upper=-.16);
    SurfaceDetail.Ramp ridge(value=abs(face),lower=0,upper=noEvent(if face<0 then 1.94 else .82-.26*pitch));
    SurfaceDetail.Ramp hollow(value=abs(face-(1.12-.37*pitch)),lower=0,upper=1.18);
    SurfaceDetail.Ramp growth(value=age,lower=-2.25,upper=-.15);
    SurfaceDetail.Ramp spent(value=age,lower=.30,upper=.69);
    SurfaceDetail.Ramp roller(value=abs(ahead),lower=0,upper=noEvent(if ahead<0 then 1.28 else .45));
    SurfaceDetail.Ramp collapse(value=age,lower=.47*duration,upper=duration+.22);
    SurfaceDetail.Ramp start(value=inland,lower=0,upper=span);
    SurfaceDetail.Ramp stop(value=inland,lower=span,upper=span+.5);
    Real ahead,pitch,face,shoal,setup,crest;
  equation
    ahead=inland-run;
    pitch=tilt.fraction;
    face=(ahead+.42*size_m*pitch)/(.34+1.52*size_m);
    shoal=growth.fraction*((.85-.51*pitch)*(1-ridge.fraction)-.16*(1-hollow.fraction));
    crest=.66*(1-roller.fraction)*(1-collapse.fraction);
    setup=.13*start.fraction*(1-stop.fraction);
    height=size_m*(setup+shoal*(1-spent.fraction)+crest*spent.fraction);
  end BoreSurface;

  model WindShoulder "Active crest and trough probes on the wind-sea atlas"
    input Real x,y,cx,cy,enabled,patchX,patchY,available,wind,bearing;
    output Real enabledFlag,u,v,s,t,gain,lod;
  protected
    Real dx,dy,rangeM;
    SurfaceDetail.Ramp breeze(value=wind,lower=3.4,upper=13);
    SurfaceDetail.Ramp fade(value=rangeM,lower=10,upper=24);
  equation
    rangeM=sqrt((x-cx)^2+(y-cy)^2);
    enabledFlag=noEvent(if enabled>0 and available>0 and wind>3.4 and rangeM<24 then 1 else 0);
    dx=cos(bearing);
    dy=sin(bearing);
    u=x-patchX-.09*dx;
    v=y-patchY-.09*dy;
    s=x-patchX-.61*dx;
    t=y-patchY-.61*dy;
    gain=(.045+.093*breeze.fraction)*(1-fade.fraction);
    lod=.92;
  end WindShoulder;

  model WindRise "Add the local wind ridge without clipping the wave crest"
    input Real beach,gain,activity,behind;
    output Real height;
  equation
    height=beach+gain*(activity/(.19+activity)-.34*behind/(.19+behind));
  end WindRise;
  annotation(Documentation(info="<html>
<p><code>CrestPattern</code> combines moving wave groups in coastal coordinates. Supply the
same time in seconds and phase to adjoining patches so that a group can pass from one patch to
the next.</p>
</html>"));
end CoastCycle;
