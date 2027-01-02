// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package WindSpill "Spilling whitecaps tracked by the active red channel of the wind sea"
  constant Real spacingX=1.8;
  constant Real spacingY=2.56;

  model WindCell "Adjacent strips share a moving cross-section on the wind-oriented lattice"
    input Real id,columns,rows,bearing,driftX,driftY,eyeX,eyeY,eyeZ,tide,available;
    output Real x,y,cellX,cellY,windX,windY,radius,visible;
  protected
    Real dx,dy,row,along,across,d;
  equation
    windX=cos(bearing);
    windY=sin(bearing);
    row=noEvent(floor(id/columns));
    dx=eyeX-driftX;
    dy=eyeY-driftY;
    cellX=noEvent(floor((dx*windX+dy*windY)/spacingX))+(id-columns*row-.5*(columns-1));
    cellY=noEvent(floor((-dx*windY+dy*windX)/spacingY))+(row-.5*(rows-1));
    along=(cellX+.5)*spacingX;
    across=(cellY+.5)*spacingY;
    x=driftX+(windX*along-windY*across);
    y=driftY+(windY*along+windX*across);
    radius=.48*columns*spacingX;
    d=sqrt((x-eyeX)^2+(y-eyeY)^2+(tide-eyeZ)^2);
    visible=noEvent(if d<=radius+2 and available>0 then 1 else 0);
  end WindCell;

  model WindStrip "A stationary point on the strip or a periodically reseeded parcel"
    input Real centerX,centerY,cellX,cellY,windX,windY,radius,eyeX,eyeY,eyeZ,tide;
    input Real seedX,seedY,seedZ,drops,clock_s;
    output Real u,x,y,along,age,fade;
  protected
    Real phase,cycle,offset,v,d;
    SurfaceDetail.Ramp endFade(value=d,lower=.58,upper=1);
  equation
    phase=clock_s*2.6+seedX+(.71*(cellX-37*noEvent(floor(cellX/37)))+.43*(cellY-37*noEvent(floor(cellY/37))));
    cycle=noEvent(floor(phase));
    age=phase-cycle;
    offset=seedY+.38197*cycle;
    v=noEvent(if drops>0 then offset-floor(offset) else seedY);
    u=noEvent(if drops>0 then .405+.087*seedZ else seedX);
    along=(cellY+v)*spacingY;
    x=centerX-windY*((v-.5)*spacingY);
    y=centerY+windX*((v-.5)*spacingY);
    d=sqrt((x-eyeX)^2+(y-eyeY)^2+(tide-eyeZ)^2)/max(.00001,radius);
    fade=1-endFade.fraction;
  end WindStrip;

  model WindWindow "Five overlapping ridge probes in downwind order"
    input Real x,y,patchX,patchY,windX,windY;
    output Real ax,ay,bx,by,cx,cy,dx,dy,ex,ey;
  equation
    ax=x-.80*windX-patchX;
    ay=y-.80*windY-patchY;
    bx=x-.40*windX-patchX;
    by=y-.40*windY-patchY;
    cx=x-patchX;
    cy=y-patchY;
    dx=x+.40*windX-patchX;
    dy=y+.40*windY-patchY;
    ex=x+.80*windX-patchX;
    ey=y+.80*windY-patchY;
  end WindWindow;

  model WindArc "Convert a short arc of the crest to the atlas's local metric"
    input Real u,v,windX,windY,nearWidth,curvature;
    output Real ax,ay,bx,by,lod;
  protected
    Real dx,dy;
  equation
    dx=-.44*windY/(nearWidth+2*curvature*abs(u-.5));
    dy=.44*windX/(nearWidth+2*curvature*abs(v-.5));
    ax=u-dx;
    ay=v-dy;
    bx=u+dx;
    by=v+dy;
    lod=1;
  end WindArc;

  model WindTap "Average along the crest to avoid isolated high texels"
    input Real center,first,last;
    output Real activity;
  equation
    activity=.5*center+.25*(first+last);
  end WindTap;

  model WindPeak "Track the weighted centroid and locate the bed beneath it"
    input Real x,y,windX,windY,left,nearLeft,middle,nearRight,right;
    input Real patchX,patchY,baseX,baseY,width,height;
    output Real px,py,source,shift,u,v,s,t;
  protected
    Real a,b,d,e,energy;
  equation
    a=.28*left;
    b=.79*nearLeft;
    d=.79*nearRight;
    e=.28*right;
    energy=a+b+middle+d+e;
    source=energy/1.72;
    shift=.52*(2*(e-a)+d-b)/(.018+energy);
    px=x+windX*shift;
    py=y+windY*shift;
    u=px-patchX;
    v=py-patchY;
    s=(px-baseX)/width;
    t=(py-baseY)/height;
  end WindPeak;

  model WindFrame "Track the spilling lip and its slower bubble trail"
    input Real x,y,windX,windY,source,shift,fade,boatX,boatY,tide,bed,r,g,b,a;
    output Real frame,weight;
  protected
    Real slope,power,spent;
    SurfaceDetail.Ramp deep(value=tide+13.7-18*bed,lower=.65,upper=2.65);
    SurfaceDetail.Ramp clear(value=sqrt((x-boatX)^2+(y-boatY)^2),lower=2.65,upper=4.3);
    SurfaceDetail.Ramp far(value=abs(shift),lower=.23,upper=.81);
    SurfaceDetail.Ramp residual(value=g,lower=.04,upper=.24);
    SurfaceDetail.Ramp fresh(value=r,lower=.04,upper=.32);
  equation
    slope=(b-128/255)*windX+(a-128/255)*windY;
    power=1.32*source/(.089+source)*deep.fraction*clear.fraction*(1-far.fraction);
    spent=residual.fraction*(1-fresh.fraction);
    frame=min(.79,max(.15,.28+.20*power-.25*slope+.21*spent));
    weight=fade*power;
  end WindFrame;

  model WindLaunch "Shoulders lose height before width. Spray leaves the downwind side"
    input Real x,y,windX,windY,along,age,u,frame,baseWeight,source,poseX,poseY;
    input Real wind,clock_s,seed,drops;
    output Real east,north,rise,weight,breadth,normalScale,launchX,launchY,visible;
  protected
    Real jet;
    CoastCycle.LipOrigin origin(x=east,y=north,crestX=x+.09*windX,crestY=y+.09*windY,lip=jet,frame=frame);
    Real sizeM,ripple,breakup,pitch,flight,speed,dropWeight,dx;
    SurfaceDetail.Ramp breeze(value=wind,lower=4,upper=13);
    SurfaceDetail.Ramp available(value=source,lower=.05,upper=.22);
    SurfaceDetail.Ramp launch(value=frame,lower=.19,upper=.40);
    SurfaceDetail.Ramp collapse(value=frame,lower=.60,upper=.83);
    SurfaceDetail.Ramp grow(value=age,lower=0,upper=.09);
    SurfaceDetail.Ramp fall(value=age,lower=.45,upper=.99);
    SurfaceDetail.Ramp beginLip(value=u,lower=.18,upper=.38);
    SurfaceDetail.Ramp endLip(value=u,lower=.55,upper=.82);
    SurfaceDetail.Ramp burst(value=weight,lower=0,upper=.25);
  equation
    sizeM=(.055+.129*breeze.fraction)*baseWeight;
    ripple=sin(8*along+3*clock_s+2*sin(3.2*along-1.4*clock_s));
    breakup=sin(4.5*along+1.3*clock_s+2.3*ripple);
    breadth=(.085+.105*breeze.fraction)*sqrt(baseWeight);
    pitch=.16*breakup+.12*ripple;
    normalScale=sizeM*(1+pitch);
    flight=drops*age*.32;
    speed=(.79+1.55*seed*seed)*(.35+.65*breeze.fraction);
    dx=breadth*(poseX-.24+pitch);
    east=x+windX*dx+windX*flight*(.25+.9*seed);
    north=y+windY*dx+windY*flight*(.25+.9*seed);
    rise=sizeM*poseY*(1+pitch+.074*sin(17*along+1.8*ripple-4*clock_s))+flight*(speed-4.905*flight);
    dropWeight=available.fraction*breeze.fraction*launch.fraction*(1-collapse.fraction)
      *grow.fraction*(1-fall.fraction);
    weight=noEvent(if drops>0 then baseWeight*dropWeight else baseWeight);
    visible=noEvent(if drops>0 and weight<.02 then 0 else 1);
    jet=beginLip.fraction*(1-endLip.fraction)*burst.fraction;
    launchX=origin.launchX;
    launchY=origin.launchY;
  end WindLaunch;

  model WindPoint "Return normals, coverage and foam coordinates on the sampled section"
    input Real incident,windSea,lift,rise,windX,windY,poseW,poseZ,breadth,normalScale;
    input Real weight,along,cellX,u,frame,clock_s;
    output Real up,normalX,normalY,normalZ,coverage,flowX,flowY;
  protected
    SurfaceDetail.Ramp cover(value=weight,lower=.02,upper=.86);
  equation
    up=incident+windSea+lift+rise;
    normalX=-windX*poseW*normalScale;
    normalY=-windY*poseW*normalScale;
    normalZ=poseZ*breadth;
    coverage=cover.fraction;
    flowX=along*.86+.13*cellX;
    flowY=u*1.6-.58*frame-.19*clock_s;
  end WindPoint;

  model WindDrop "Small high flecks above the dense aerated lip"
    input Real seed,clipW,weight,occluded;
    output Real coverage,diameter;
  equation
    coverage=(1-occluded)*weight;
    diameter=min(14,max(1,(69-58*seed)/max(.4,clipW)));
  end WindDrop;
  annotation(Documentation(info="<html>
<p><code>WindCell</code> resolves the wind direction from a bearing in radians. Neighbouring
strips share a moving cross-section, so evaluate them at the same bearing and time to keep
their edges together.</p>
</html>"));
end WindSpill;
