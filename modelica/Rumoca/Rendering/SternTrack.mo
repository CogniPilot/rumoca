// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package SternTrack "Water-frame tracks and spray from measured hull sections"
  model Continuous "Keep separate histories across rewinds and interrupted deliveries"
    input Real now,previous;
    output Real keep;
  equation
    keep=noEvent(if now>=previous and now-previous<=.26 then 1 else 0);
  end Continuous;

  model Contact "Water-frame release centre and aeration from flux through the stern"
    input Real eastA,northA,wetA,eastB,northB,wetB,driftE,driftN,speed,twin;
    output Real east,north,strength,breaking;
  protected
    Real dx,dy,inboard,wet,spacing,forward,area,surge;
  equation
    dx=eastB-eastA;
    dy=northB-northA;
    inboard=.42*wetB;
    wet=wetA+inboard;
    spacing=sqrt(dx*dx+dy*dy);
    area=max(0,wet)/max(.1,spacing);
    surge=max(0,speed);
    strength=min(1,area*surge/.11);
    breaking=twin*strength*min(1,max(0,(surge-4)/5));
    forward=noEvent(if wet>1e-9 then inboard/max(1e-9,wet) else 0);
    east=eastA+forward*dx-driftE;
    north=northA+forward*dy-driftN;
  end Contact;

  model Spread "Aeration decays while turbulent mixing broadens the old track"
    input Real now,born,strength,breaking,twin;
    output Real opacity,width;
  protected
    Real age;
    SurfaceDetail.Ramp fade(value=age-3.6,lower=0,upper=1.4);
  equation
    age=max(0,now-born);
    width=noEvent(if twin>0 then .16 else .20)+.16*strength+.08*age+
      breaking*(.28+.34*(1-exp(-1.6*age)));
    opacity=strength*exp(-age*.43)*(1-fade.fraction);
  end Spread;

  model Shoulders "Aerated sides of a ventilated transom follow its recorded path"
    input Real index,east,north,coverage,olderEast,olderNorth,olderCoverage;
    output Real portE,portN,starboardE,starboardN,strength,width;
  protected
    constant Real dt=Rumoca.Marine.Environment.SurfaceHullWake.interval;
    WaterQuery.WetPair pair(head=coverage,tail=olderCoverage);
    Real dx,dy,ds,age,speed,breaking,offset;
  equation
    dx=east-olderEast;
    dy=north-olderNorth;
    ds=sqrt(dx*dx+dy*dy);
    age=index*dt;
    speed=ds/dt;
    breaking=noEvent(if pair.connected>0 and speed<=30 then min(1,max(0,(speed-3)/6)) else 0);
    offset=(1.85+age*min(3.5,.22*speed))/max(.3,ds);
    portE=east-dy*offset;
    portN=north+dx*offset;
    starboardE=east+dy*offset;
    starboardN=north-dx*offset;
    strength=breaking*coverage*exp(-age*.33);
    width=.82+.49*age+.32*breaking;
  end Shoulders;

  model Course "Vessel heading and forward flow for a pair of sailing hulls"
    input Real sternE,sternN,bowE,bowN,surge;
    output Real heading,speed;
  equation
    heading=noEvent(if abs(bowE-sternE)+abs(bowN-sternN)>0 then atan2(bowN-sternN,bowE-sternE) else 0);
    speed=max(0,surge);
  end Course;

  model Spray "Water intercepted by the last two bow sections, released outboard"
    input Real hull,heading,aftE,aftN,midE,midN,midVolume,bowE,bowN,bowVolume;
    output Real midJetE,midJetN,bowJetE,bowJetN,midArea,bowArea;
  protected
    Real outE,outN,side,midStep,bowStep;
  equation
    side=noEvent(if hull<1 then 1 else -1);
    outE=-sin(heading)*side;
    outN=cos(heading)*side;
    midJetE=midE+.16*outE;
    midJetN=midN+.16*outN;
    bowJetE=bowE+.095*outE;
    bowJetN=bowN+.095*outN;
    midStep=max(.1,sqrt((midE-aftE)^2+(midN-aftN)^2));
    bowStep=max(.1,sqrt((bowE-midE)^2+(bowN-midN)^2));
    bowArea=max(0,bowVolume)/bowStep;
    midArea=max(0,midVolume/midStep-bowArea);
  end Spray;

  model Segment "Precompute each wet interval and its support before rasterization"
    input Real eastA,northA,opacityA,widthA,eastB,northB,opacityB,widthB;
    output Real visible,dx,dy,du,dv,widthDelta,opacityDelta,left,right,bottom,top;
  protected
    WaterQuery.WetPair pair(head=opacityA,tail=opacityB);
    Real lengthSq,width;
  equation
    dx=eastB-eastA;
    dy=northB-northA;
    lengthSq=dx*dx+dy*dy;
    visible=noEvent(if pair.connected>0 and max(opacityA,opacityB)>=.015 and lengthSq>=.02^2 then 1 else 0);
    du=dx/max(.02^2,lengthSq);
    dv=dy/max(.02^2,lengthSq);
    widthDelta=widthB-widthA;
    opacityDelta=opacityB-opacityA;
    width=max(widthA,widthB);
    left=min(eastA,eastB)-width;
    right=max(eastA,eastB)+width;
    bottom=min(northA,northB)-width;
    top=max(northA,northB)+width;
  end Segment;

  model Extent "A padded water-frame patch with a minimum physical resolution"
    input Real west,south,east,north,resolution;
    output Real x,y,stepE,stepN,inverseWidth,inverseHeight;
  protected
    Real width,height;
  equation
    width=max(12,east-west+1);
    height=max(12,north-south+1);
    x=.5*(west+east-width);
    y=.5*(south+north-height);
    stepE=width/resolution;
    stepN=height/resolution;
    inverseWidth=1/width;
    inverseHeight=1/height;
  end Extent;

  model Bounds "Clip a segment to texel centres and locate its first sample"
    input Real left,right,bottom,top,x,y,stepE,stepN,resolution,startE,startN;
    output Real i0,i1,j0,j1,firstX,rowOrigin;
  equation
    i0=max(0,-noEvent(floor(.5-(left-x)/stepE)));
    i1=min(resolution-1,noEvent(floor((right-x)/stepE-.5)));
    j0=max(0,-noEvent(floor(.5-(bottom-y)/stepN)));
    j1=min(resolution-1,noEvent(floor((top-y)/stepN-.5)));
    firstX=x+(i0+.5)*stepE-startE;
    rowOrigin=y-startN;
  end Bounds;

  model Pixel "Unsigned red-channel coverage of a tapered stern interval"
    input Real x,y,dx,dy,du,dv,width,widthDelta,opacity,opacityDelta;
    output Real value;
  protected
    Real fraction,span;
    WaterQuery.TrackOffset offset(x=x,y=y,dx=dx,dy=dy,along=fraction);
    SurfaceDetail.Ramp edge(value=offset.distanceSq/(span*span)-.06,lower=0,upper=.77);
  equation
    fraction=min(1,max(0,x*du+y*dv));
    span=width+widthDelta*fraction;
    value=255*(1-edge.fraction)*(opacity+opacityDelta*fraction);
  end Pixel;
  annotation(Documentation(info="<html>
<p>The track history survives a forward time gap of at most 0.26 s. A rewind or longer
interruption starts a separate track so the display does not draw spray between unrelated
positions.</p>
</html>"));
end SternTrack;
