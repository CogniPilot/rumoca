// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package CoastCrest "Curling breaker, impact jet and droplets over the intertidal shelf"
  model BreakAxis
    input Real x,y;
    output Real nx,ny,span;
  equation
    span=max(.00001,sqrt(x*x+y*y));
    nx=x/span;
    ny=y/span;
  end BreakAxis;

  model BreakFrame
    input Real phase;
    output Real frame,visible;
  protected
    CoastCycle.LipFrame timing(age=phase);
  equation
    frame=timing.frame;
    visible=noEvent(if phase> -1.65 and phase<1.85 then 1 else 0);
  end BreakFrame;

  model BreakSection "Parameterize the folding section and births in its impact window"
    input Real x,y,seed,drops,phase,strength,facing,frame,scale,harbor;
    output Real u,age,weight,strike,lip,sizeM;
  protected
    Real t;
    SurfaceDetail.Ramp start(value=frame,lower=0,upper=.21);
    SurfaceDetail.Ramp stop(value=frame,lower=.78,upper=1);
    SurfaceDetail.Ramp entry(value=frame,lower=.39,upper=.56);
    SurfaceDetail.Ramp leave(value=frame,lower=.58,upper=.75);
    SurfaceDetail.Ramp foot(value=u,lower=.18,upper=.38);
    SurfaceDetail.Ramp tip(value=u,lower=.58,upper=.76);
  equation
    sizeM=scale*harbor;
    t=y+2.25*phase;
    age=t-noEvent(floor(t));
    u=noEvent(if drops>0 then .46+.08*seed else x);
    weight=start.fraction*(1-stop.fraction)*(.30+.70*strength)*(.48+.52*facing);
    strike=entry.fraction*(1-leave.fraction);
    lip=foot.fraction*(1-tip.fraction);
  end BreakSection;

  model BreakLaunch "Lip overturning and short flights off the impact face"
    input Real px,py,nx,ny,run,sizeM,ragged,age,lip,strike,seedX,seedZ,drops,clock_s,poseX,poseY;
    output Real x,y,crestX,crestY,z;
  protected
    Real chop,shift,side,distance_m;
  equation
    chop=sin(14.1*px-9.7*py+2.9*clock_s+ragged);
    shift=poseX+noEvent(if drops>0 then age*(.54+seedX*.96)+.10*ragged
      else lip*(.12*ragged+.07*chop)*strike);
    z=poseY+noEvent(if drops>0 then age*(.76+2.1*seedZ-3.8*age)+.10*ragged
      else lip*(.10*ragged+.07*chop)*strike);
    side=drops*.21*(seedZ-.5);
    distance_m=run+sizeM*shift;
    x=px+nx*distance_m-ny*side;
    y=py+ny*distance_m+nx*side;
    crestX=px+nx*run;
    crestY=py+ny*run;
  end BreakLaunch;

  model BreakPoint "Return the falling sheet to the water, carrying texture across the fold"
    input Real frame,lip,sizeM,z,u,seedY,ragged,nx,ny,poseW,tide,incident,windSea,lift;
    output Real up,normalX,normalY,flowX,flowY;
  protected
    SurfaceDetail.Ramp enter(value=frame,lower=.43,upper=.55);
    SurfaceDetail.Ramp leave(value=frame,lower=.56,upper=.69);
    Real impact;
  equation
    impact=enter.fraction*(1-leave.fraction);
    up=incident+windSea+lift+sizeM*(z-.24*impact*lip);
    normalX=-nx*poseW;
    normalY=-ny*poseW;
    flowX=193*seedY+.07*ragged;
    flowY=u*1.07-.67*frame+.13*ragged-.84*(up-tide);
  end BreakPoint;

  model BreakDrop "Resolve the spray lifetime and its projected diameter"
    input Real weight,frame,age,seed,sizeM,clipW;
    output Real coverage,diameter;
  protected
    SurfaceDetail.Ramp a(value=frame,lower=.31,upper=.44);
    SurfaceDetail.Ramp b(value=frame,lower=.58,upper=.76);
    SurfaceDetail.Ramp c(value=age,lower=0,upper=.11);
    SurfaceDetail.Ramp d(value=age,lower=.41,upper=.85);
  equation
    coverage=weight*a.fraction*(1-b.fraction)*c.fraction*(1-d.fraction);
    diameter=min(16,max(1,(53-44*seed)*min(1,sizeM*5)/max(.3,clipW)));
  end BreakDrop;

  model DropPixel "Spray scattered from the shoal or a spilling whitecap"
    input Real u,v,sunUp,storm,weight,under;
    output Real red,green,blue,alpha;
  protected
    CoastWash.Daylight sky(sunUp=sunUp,storm=storm);
    SurfaceDetail.Ramp rim(value=sqrt((u-.5)^2+(v-.5)^2),lower=.04,upper=.49);
    Real light;
  equation
    light=.1+.9*sky.day;
    red=.84*light;
    green=.92*light;
    blue=.94*light;
    alpha=.66*weight*(1-rim.fraction)*(1-under);
  end DropPixel;

  model FoldSeam "Return both ends of the curling section below the incident surface"
    input Real up,u,weight;
    output Real height;
  protected
    SurfaceDetail.Ramp first(value=u,lower=.02,upper=.23);
    SurfaceDetail.Ramp last(value=u,lower=.79,upper=.98);
    SurfaceDetail.Ramp fade(value=weight,lower=0,upper=.10);
  equation
    height=up-(.065*(1-first.fraction*(1-last.fraction))+.04*(1-fade.fraction));
  end FoldSeam;
end CoastCrest;
