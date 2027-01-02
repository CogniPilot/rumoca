// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package SubseaParticles "Survey vehicle viewport and suspended matter in the lamp beams"
  model ParticleLayout "Pool sizes and dimensions of the sediment volume around the eye"
    input Real mobile;
    output Real batch,blocks,count,radius,span,bubbles;
  equation
    batch=125 "The current probe accepts a five by five by five stencil";
    blocks=if noEvent(mobile>0) then 10 else 20;
    count=batch*blocks;
    radius=6.5;
    span=2*radius;
    bubbles=800;
  end ParticleLayout;

  model SiltSeed "Initial world coordinate from a uniform draw"
    input Real draw,span;
    output Real coordinate;
  equation
    coordinate=(draw-.5)*span;
  end SiltSeed;

  model SiltFrame "Refresh the whole field on entry or discontinuity, then one block per probe interval"
    input Real clock_s,priorTime,wasVisible;
    input Real eyeX,eyeY,eyeZ,priorX,priorY,priorZ,surface,radius;
    input Real blocks,cursor,deadline;
    output Real visible,dt,first,samples,nextBlock,nextSample;
  protected
    Real reset,due;
  equation
    visible=if noEvent(eyeZ<surface-.025) then 1 else 0;
    reset=if noEvent(wasVisible<=0 or clock_s<priorTime or
      (eyeX-priorX)^2+(eyeY-priorY)^2+(eyeZ-priorZ)^2>radius^2) then 1 else 0;
    dt=if noEvent(visible>0 and reset<=0) then min(.15,max(0,clock_s-priorTime)) else 0;
    due=if noEvent(visible>0 and (reset>0 or clock_s>=deadline)) then 1 else 0;
    first=if noEvent(reset>0) then 0 else cursor;
    samples=if noEvent(due<=0) then 0 elseif noEvent(reset>0) then blocks else 1;
    nextBlock=if noEvent(due<=0) then cursor elseif noEvent(reset>0 or cursor+1>=blocks) then 0 else cursor+1;
    nextSample=if noEvent(due>0) then clock_s+.22 else deadline;
  end SiltFrame;

  model SiltCoordinate "Advect in the world frame and wrap by whole spans at the edge of the volume"
    input Real position,speed,dt,center,radius,span;
    output Real coordinate;
  protected
    Real offset;
  equation
    offset=position+dt*speed-center;
    coordinate=center+offset-span*noEvent(floor((offset+radius)/span));
  end SiltCoordinate;

  model PropellerSpin "Shaft phase, downstream direction and need for a near-surface probe"
    input Real angle,handed,rpm,dt,centerZ;
    output Real phase,direction,active,probe;
  protected
    constant Real pi=3.141592653589793;
    Real turn,cycles;
  equation
    turn=angle+handed*rpm*pi/30*dt;
    cycles=noEvent(floor(abs(turn)/(2*pi)));
    phase=turn-2*pi*(if noEvent(turn<0) then -cycles else cycles);
    direction=if noEvent(rpm>0) then -1 elseif noEvent(rpm<0) then 1 else 0;
    active=if noEvent(abs(rpm)>0 and abs(dt)>0) then 1 else 0;
    probe=if noEvent(active>0 and centerZ> -2) then 1 else 0;
  end PropellerSpin;

  model BubbleJet "A loaded jet entrains air near the surface in addition to the simulated cavitation"
    input Real rpm,dt,cavitation,centerZ,axisZ,known,surface,credit;
    output Real emissions,remainder,speed;
  protected
    Real immersion,depth,loading,ventilation,total;
  equation
    immersion=.0425*sqrt(max(0,1-axisZ*axisZ));
    depth=surface-centerZ;
    loading=min(1,abs(rpm)/1000);
    ventilation=if noEvent(known>0) then max(0,1-max(0,depth-immersion)/.085)*loading*loading else 0;
    total=if noEvent(known>0 and depth<=-immersion) then credit
      else credit+dt*(18*loading+120*cavitation+36*ventilation);
    emissions=max(0,noEvent(floor(total)));
    remainder=total-emissions;
    speed=.35+abs(rpm)*.00035;
  end BubbleJet;

  model BubbleOutlet "Seed in the blade annulus just past the downstream lip of the guard"
    input Real direction,angleDraw,radialDraw;
    output Real x,y,z;
  protected
    Real angle,radius;
  equation
    angle=2*3.141592653589793*angleDraw;
    radius=.02+.02*radialDraw;
    x=radius*cos(angle);
    y=radius*sin(angle);
    z=.0275*direction;
  end BubbleOutlet;

  model BubbleWet "An outlet above the sampled surface cannot inject bubbles"
    input Real known,surface,z;
    output Real admitted;
  equation
    admitted=if noEvent(known>0 and z>surface) then 0 else 1;
  end BubbleWet;

  model BubbleSeed "Carry bubbles in the local flow with a turbulent jet and buoyant rise"
    input Real slot,capacity,lifeDraw,axisX,axisY,axisZ,speed;
    input Real currentX,currentY,currentZ,drawX,drawY,drawZ;
    output Real remaining,strength,vx,vy,vz,nextSlot;
  equation
    remaining=.25+.55*lifeDraw;
    strength=.8;
    vx=currentX+axisX*speed+.17*(drawX-.5);
    vy=currentY+axisY*speed+.17*(drawY-.5);
    vz=currentZ+axisZ*speed+.17*(drawZ-.5)+.23;
    nextSlot=if noEvent(slot+1>=capacity) then 0 else slot+1;
  end BubbleSeed;

  model BubbleStep "Advance live bubbles and fade during the last part of their lifetime"
    input Real lifetime,dt,x0,y0,z0,vx,vy,vz;
    output Real remaining,strength,x,y,z;
  protected
    Real elapsed;
  equation
    elapsed=if noEvent(lifetime>0) then dt else 0;
    remaining=lifetime-elapsed;
    strength=min(.85,max(0,remaining*2));
    x=x0+elapsed*vx;
    y=y0+elapsed*vy;
    z=z0+elapsed*vz;
  end BubbleStep;

  model WindowAlpha "Increase acrylic opacity at grazing angles"
    input Real base,nx,ny,nz,viewX,viewY,viewZ;
    output Real alpha;
  protected
    Real facing;
  equation
    facing=(nx*viewX+ny*viewY+nz*viewZ)/max(.000001,sqrt(viewX^2+viewY^2+viewZ^2));
    alpha=base+(.55-base)*(1-min(1,max(0,facing)))^4;
  end WindowAlpha;

  model ParticleLamp "Attenuated contribution from a single survey lamp"
    input Real x,y,z,lampX,lampY,lampZ,aimX,aimY,aimZ,angle,reach;
    output Real light;
  protected
    Real dx,dy,dz,distance_m,facing,cone,ax,ay,az,axisLength;
    SurfaceDetail.Ramp edge(value=facing,lower=cone,upper=max(cone+1e-7,min(1,cone+.065)));
    SurfaceDetail.Ramp fade(value=distance_m,lower=.5*reach,upper=max(.000001,reach));
  equation
    dx=x-lampX;
    dy=y-lampY;
    dz=z-lampZ;
    ax=aimX-lampX;
    ay=aimY-lampY;
    az=aimZ-lampZ;
    axisLength=max(.000001,sqrt(ax*ax+ay*ay+az*az));
    cone=cos(angle);
    distance_m=sqrt(dx*dx+dy*dy+dz*dz);
    facing=(dx*ax+dy*ay+dz*az)/(max(.01,distance_m)*axisLength);
    light=if noEvent(reach>0) then edge.fraction*(1-fade.fraction)/(1+.1*distance_m^2) else 0;
  end ParticleLamp;

  partial model IlluminatedPoint "Irradiance at a world-space particle from the two survey lamps"
    input Real x,y,z,ambient;
    input Real leftX,leftY,leftZ,leftAimX,leftAimY,leftAimZ,leftAngle,leftReach;
    input Real rightX,rightY,rightZ,rightAimX,rightAimY,rightAimZ,rightAngle,rightReach;
    output Real pixelSize,brightness;
  protected
    ParticleLamp left(x=x,y=y,z=z,lampX=leftX,lampY=leftY,lampZ=leftZ,
      aimX=leftAimX,aimY=leftAimY,aimZ=leftAimZ,angle=leftAngle,reach=leftReach);
    ParticleLamp right(x=x,y=y,z=z,lampX=rightX,lampY=rightY,lampZ=rightZ,
      aimX=rightAimX,aimY=rightAimY,aimZ=rightAimZ,angle=rightAngle,reach=rightReach);
    Real direct;
  equation
    direct=min(1,left.light+right.light);
    annotation(Documentation(info="<html><p>Positions and aim points share the particle's
    world frame. Each lamp supplies a cone half-angle in radians and a range in metres.
    Set the range to zero for an absent lamp. The two contributions saturate before
    the particle material applies its response to ambient and direct light.</p></html>"));
  end IlluminatedPoint;

  model BubblePoint "Project a 4.4 mm bubble and conserve area below one pixel"
    extends IlluminatedPoint;
    input Real strength,viewZ,pixels,cssHeight,projection;
  protected
    Real diameter,lit;
  equation
    diameter=min(5.6*pixels/max(1,cssHeight),.0022*pixels*projection/max(.05,-viewZ));
    pixelSize=max(1,diameter);
    lit=min(1,.8*ambient+.95*direct);
    brightness=strength*min(1,diameter*diameter)*lit;
  end BubblePoint;

  model BubblePixel "Bright annulus with a soft outer edge"
    input Real u,v,brightness;
    output Real red,green,blue,alpha;
  protected
    Real radius;
    SurfaceDetail.Ramp rim(value=radius,lower=.45,upper=.86);
    SurfaceDetail.Ramp edge(value=radius,lower=.86,upper=1);
  equation
    radius=2*sqrt((u-.5)^2+(v-.5)^2);
    red=.75;
    green=.94;
    blue=.98;
    alpha=brightness*(.2+.7*rim.fraction)*(1-edge.fraction);
  end BubblePixel;

  model SiltPoint "Tumbling grains fade near the eye, surface and visibility limit"
    extends IlluminatedPoint;
    input Real grain,eyeX,eyeY,eyeZ,surface,clock_s,pixels;
  protected
    Real d,diameter,turn,lit;
    SurfaceDetail.Ramp glint(value=turn,lower=-.65,upper=.63);
    SurfaceDetail.Ramp distant(value=d,lower=4.4,upper=6.4);
    SurfaceDetail.Ramp close(value=d,lower=.12,upper=.48);
    SurfaceDetail.Ramp wet(value=surface-z,lower=.015,upper=.13);
  equation
    d=sqrt((x-eyeX)^2+(y-eyeY)^2+(z-eyeZ)^2);
    diameter=max(1.45,pixels*max(1.15,min(3.2,1+(1+2.35*grain)/max(.55,d))))*(.25+.75*grain^3);
    turn=sin(clock_s*(.72+.93*grain)+71*grain)+.28*sin(clock_s*.92+43*grain);
    lit=(.39*ambient+.78*direct)*(.46+.54*grain);
    pixelSize=max(1,diameter);
    brightness=lit*(1-distant.fraction)*close.fraction*wet.fraction*glint.fraction*min(1,diameter*diameter);
  end SiltPoint;

  model SiltPixel "Diffuse footprint of suspended sediment"
    input Real u,v,brightness;
    output Real red,green,blue,alpha;
  protected
    SurfaceDetail.Ramp edge(value=(2*u-1)^2+(2*v-1)^2,lower=.16,upper=1);
  equation
    red=.60;
    green=.76;
    blue=.77;
    alpha=brightness*(1-edge.fraction);
  end SiltPixel;
  annotation(Documentation(info="<html>
<p>Use <code>ParticleLayout</code> to choose the pool for the viewing device. Keep the input
to <code>SiltSeed</code> fixed when comparing two views of the same suspended sediment.</p>
</html>"));
end SubseaParticles;
