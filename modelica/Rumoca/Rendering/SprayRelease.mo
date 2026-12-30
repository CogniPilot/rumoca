within Rumoca.Rendering;
package SprayRelease "Water released from sampled sections of a planing or displacement hull"
  constant Real initialSeed=6173 "A negative parcel state starts a fresh hull spray stream";

  model DisplacedFlow "Forward volume change and positive advected line sources in m3/s"
    input Real v1,v2,v3,prev1,prev2,prev3,q1,q2,q3,dt;
    output Real volume,rate,advected;
  protected
    Real interval;
  equation
    volume=v1+v2+v3;
    interval=max(.0001,dt);
    rate=if noEvent(dt>.0001 and dt<=.4) then
      (v1-prev1)/interval+(v2-prev2)/interval+(v3-prev3)/interval else 0;
    advected=max(0,q1)+max(0,q2)+max(0,q3);
  end DisplacedFlow;

  model HullAxes
    input Real heading;
    output Real c,s;
  equation
    c=cos(heading);
    s=sin(heading);
  end HullAxes;

  model HullInterval "Only interpolate releases between adjacent samples of a moving hull"
    input Real now,previous,planing;
    output Real dt,reset;
  protected
    Real elapsed;
  equation
    elapsed=now-previous;
    reset=if noEvent(elapsed<0 or elapsed>.25 or (planing>0 and elapsed>0 and elapsed<.00001))
      then 1 else 0;
    dt=if noEvent(reset>0) then 0 else elapsed;
  end HullInterval;

  model HullProbe "Sample coordinates of a hull vertex and its height relative to the boat datum"
    input Real originEast,originNorth,qx,qy,qz,qw,forward,port,up;
    output Real east,north,height;
  protected
    HoistView.Transform offset(qx=qx,qy=qy,qz=qz,qw=qw,
      east=forward,north=port,height=up,ox=0,oy=0,oz=0);
  equation
    east=originEast+offset.x;
    north=originNorth+offset.y;
    height=offset.z;
  end HullProbe;

  model KeelCrossing "Locate the leading intersection of the keel with the free surface"
    input Real east,north,up,base,level,lastEast,lastNorth,lastImmersion;
    output Real immersion,leadingX,leadingY;
  protected
    Real f;
  equation
    immersion=level-base-up;
    f=if noEvent(immersion>0) then 1 elseif noEvent(lastImmersion>0) then
      lastImmersion/max(1e-12,lastImmersion-immersion) else 0;
    leadingX=lastEast+f*(east-lastEast);
    leadingY=lastNorth+f*(north-lastNorth);
  end KeelCrossing;

  model WetChine "Weight the wetted V from stern to bow. Only the airborne sheet reaches the outboard chine"
    input Real side,c,s,keelX,keelY,px,py,level,base,up,oldDepth,dt,immersion,beam,support;
    input Real lastWeight,lastReach,lastX,lastY,lastEntry,lastWet;
    output Real weight,reach,x,y,entry,wet,depth;
  protected
    Real bank,rate,wetFraction,fraction,w,mix,dx,dy;
  equation
    bank=1-2*side;
    depth=level-base-up;
    rate=if noEvent(dt>0) then (depth-oldDepth)/max(1e-12,dt) else 0;
    wetFraction=if noEvent(depth>=0) then 1 else max(0,immersion)/max(1e-12,immersion-depth);
    fraction=wetFraction+(1-wetFraction)*min(1,1.6*support);
    w=min(1,max(0,immersion*5))*max(.15,beam)*fraction;
    weight=if noEvent(immersion>0) then lastWeight*.4+w else lastWeight
      "A dry keel changes the depth history but contributes no section";
    mix=w/max(1e-12,weight);
    dx=px-keelX;
    dy=py-keelY;
    reach=lastReach*(1-mix)+mix*(fraction-wetFraction)*sqrt(dx*dx+dy*dy);
    x=lastX*(1-mix)+mix*(keelX+wetFraction*dx-s*bank*.035);
    y=lastY*(1-mix)+mix*(keelY+wetFraction*dy+c*bank*.035);
    entry=max(0,lastEntry*(1-mix)+mix*rate);
    wet=max(lastWet,w);
  end WetChine;

  model PlaningPower "Impact and dynamic support entrain air faster than the bubbles disperse"
    input Real volume,rate,advected,flux,vertical,lateral,speed,entry,wet,support;
    input Real dt,valid,oldX,oldY,oldPower,oldLift,x,y,c,s,side,reach,leadingX,leadingY,detail;
    output Real power,lift,running,lead,inset,east,north,count,spraySpeed,sheet,sheetSpeed;
  protected
    Real bank,impact,heave,displaced,target,riseSpeed,keep,emissions;
  equation
    bank=1-2*side;
    heave=max(0,rate)*.24/max(.3,volume);
    impact=min(4,.55*entry+.75*heave);
    displaced=min(1,volume/.38)*(1-exp(-.38*max(0,advected+rate)-.65*impact-3*flux));
    running=min(1,1.4*support)*min(1,wet/.42);
    target=1-(1-displaced)*(1-running);
    riseSpeed=min(6,max(if noEvent(flux>0) then vertical else 0,(.14+.045*running)*speed)+1.1*impact);
    keep=if noEvent((x-oldX)^2+(y-oldY)^2<36) then valid else 0;
    power=target+keep*(oldPower-target)*exp(-dt/(if noEvent(target>oldPower) then .055 else .48));
    lift=riseSpeed+keep*(oldLift-riseSpeed)*exp(-dt/(if noEvent(riseSpeed>oldLift) then .055 else .19));
    lead=max(0,c*(leadingX-x)+s*(leadingY-y));
    inset=bank*(s*(leadingX-x)-c*(leadingY-y));
    east=x-s*bank*reach;
    north=y+c*bank*reach;
    emissions=if noEvent(detail<2) then 480 elseif noEvent(detail<3) then 2800 else 28000;
    count=if noEvent(valid>0 and power>.03 and (east-oldX)^2+(north-oldY)^2<36) then
      -noEvent(floor(-emissions*dt*power)) else 0;
    spraySpeed=max(.32*speed,if noEvent(flux>0) then abs(lateral) else 0);
    sheet=if noEvent(power>.002) then 1 else 0;
    sheetSpeed=max(0,speed);
  end PlaningPower;

  model PlaningDrop "Sample the low inboard sheet and the outer fan along the same release line"
    input Real side,c,s,running,lead,reach,inset,speed,spraySpeed,entry,lift,detail;
    input Real oldX,oldY,oldZ,x,y,z,stamp,dt,i,count;
    input Real seed;
    output Real east,north,up,birth,ve,vn,vu,radius,level,clearance,nextSeed;
  protected
    ParcelSample parcel(seed=seed,chooseSide=1);
    Real bank,spread,f,travel,lateral,forward,across;
  equation
    bank=1-2*side;
    spread=running*parcel.fraction^2;
    f=(i+parcel.side)/count;
    travel=(parcel.a-.57)*1.15*(1-spread)+lead*spread;
    lateral=bank*(reach+inset)*spread;
    forward=speed*(.18+parcel.b*.43);
    across=bank*(.31+parcel.c*.66)*min(7,spraySpeed+entry*.67);
    east=oldX+f*(x-oldX)+c*travel+s*lateral;
    north=oldY+f*(y-oldY)+s*travel-c*lateral;
    level=oldZ+f*(z-oldZ);
    up=level+.05;
    birth=stamp+f*dt;
    ve=c*forward-s*across;
    vn=s*forward+c*across;
    vu=lift*(1-.72*spread)*(.27+.78*parcel.e)*(if noEvent(parcel.d<.54) then 1.16 else 1);
    radius=(if noEvent(parcel.d<.54) then .017+.031*parcel.f else .002+.007*parcel.f)*(if noEvent(detail<2) then 1.45 else 1);
    clearance=.03;
    nextSeed=parcel.nextSeed;
  end PlaningDrop;

  model PontoonJet "Filter the jet in hull axes so the shoulder stays attached during a turn"
    input Real volume,rate,advected,side,alongJet,beamJet,vertical,releaseRate,dt;
    input Real valid,oldPower,oldAlong,oldBeam,oldLift,boatX,boatY,c,s,detail,seed;
    output Real power,along,beam,lift,x,y,count,sheet,more,nextSeed;
  protected
    Volume.Variate trial(seed=if noEvent(seed<0) then initialSeed else seed,restartCloud=0);
    Real flux,entry,active,target,rise,blend,follow,emissions;
  equation
    flux=max(0,advected+rate);
    entry=max(0,rate);
    active=if noEvent(vertical>0 and flux>0) then 1 else 0;
    target=active*volume/(volume+.043)*(1-exp(-5*flux-55*releaseRate-3*entry));
    rise=min(3.5,vertical+.15*entry/max(1e-12,volume));
    blend=1-valid*exp(-dt/.16);
    power=oldPower+blend*(target-oldPower);
    follow=if noEvent(valid>0) then active*blend else 1;
    beam=oldBeam+follow*(beamJet-(1-2*side)*.092-oldBeam);
    along=oldAlong+follow*(alongJet-oldAlong);
    lift=oldLift+follow*(rise-oldLift);
    x=boatX+c*along-s*beam;
    y=boatY+s*along+c*beam;
    emissions=if noEvent(detail<2) then 180 elseif noEvent(detail<3) then 650 else 1680;
    count=if noEvent(releaseRate>0) then active*min(140,emissions*dt*power) else 0;
    sheet=if noEvent(power>=.025) then 1 else 0;
    more=if noEvent(sheet>0 and trial.value<count) then 1 else 0;
    nextSeed=if noEvent(sheet>0 and count>0) then trial.nextSeed else seed
      "Only a releasing jet consumes the trial for its first parcel";
  end PontoonJet;

  model ImpactView "Attenuation at the listener, surface foam and burst for one water entry"
    input Real stamp,speed,now,previousSound,x,y,z,listenerX,listenerY,listenerUp;
    input Real rightX,rightY,rightUp,previousScore;
    output Real visible,wash,mark,score,distance,pan,rise,count,audible;
  protected
    Real age,power,fresh,dx,dy,dz;
  equation
    dx=x-listenerX;
    dy=y-listenerY;
    dz=z-listenerUp;
    age=now-stamp;
    visible=if noEvent(speed>0 and age<=.65 and age>=-.1) then 1 else 0;
    fresh=if noEvent(age<=.24) then visible else 0;
    distance=sqrt(dx*dx+dy*dy+dz*dz);
    power=min(1,speed/1.8);
    mark=if noEvent(distance<85) then visible else 0;
    wash=power*exp(-max(0,age)/.22);
    rise=min(5.4,1.45+1.24*speed);
    count=if noEvent(distance<50) then fresh*(24+88*power) else 0;
    score=fresh*speed/(1+distance);
    pan=(dx*rightX+dy*rightY+dz*rightUp)/max(1,distance);
    audible=if noEvent(now-previousSound>.22 and score>previousScore) then fresh else 0;
  end ImpactView;

  model ImpactDrop "Short wind-swept burst at a registered impact site"
    input Real x,y,z,stamp,windEast,windNorth,rise,i,seed;
    output Real east,north,up,birth,ve,vn,vu,radius,level,clearance,nextSeed;
  protected
    ParcelSample parcel(seed=seed,chooseSide=0);
    Real angle,spread,vx,vy;
  equation
    angle=2.39996*i;
    spread=.24+.48*rise*parcel.fraction;
    vx=spread*cos(angle);
    vy=spread*sin(angle);
    east=x+.075*vx;
    north=y+.075*vy;
    up=z+.035;
    birth=stamp+.065*parcel.a;
    ve=vx+.07*windEast;
    vn=vy+.07*windNorth;
    vu=rise*(.36+.72*parcel.b);
    radius=.008+.018*parcel.c;
    level=z;
    clearance=.025;
    nextSeed=parcel.positionSeed;
  end ImpactDrop;

  model ReentryDrop "Elliptic burst from a body crossing back into the water"
    input Real x,y,z,stamp,c,s,eastSpeed,northSpeed,downSpeed,halfBeam,halfLength,i;
    output Real east,north,up,birth,ve,vn,vu,radius,level,clearance,count;
  protected
    Real angle,spread,across,along,dx,dy;
  equation
    count=96;
    angle=2.39996*i;
    spread=.22+.08*(i-11*noEvent(floor(i/11)));
    across=halfBeam*cos(angle)*spread;
    along=halfLength*sin(angle)*spread;
    dx=along*c-across*s;
    dy=along*s+across*c;
    east=x+dx;
    north=y+dy;
    up=z+.035;
    birth=stamp;
    ve=.22*eastSpeed+dx;
    vn=.22*northSpeed+dy;
    vu=min(6,downSpeed)*(.22+.48*(i*17-23*noEvent(floor(i*17/23)))/22);
    radius=.011+.013*spread;
    level=z;
    clearance=.035;
  end ReentryDrop;

  model SampleInterval "Discard discontinuous motion and skip duplicate simulation frames"
    input Real now,previous,shoulder;
    output Real reset,dt,sampleNow;
  protected
    Real elapsed;
  equation
    elapsed=now-previous;
    reset=if noEvent(elapsed<0 or elapsed>.5) then 1 else 0;
    dt=if noEvent(reset>0) then 0 else elapsed;
    sampleNow=if noEvent(shoulder>0 or dt<=0 or dt>=.035) then 1 else 0;
  end SampleInterval;

  model SpraySection "Measure entry rate and the age of the film on an exposed edge"
    input Real dt,height,level,area,lastArea,speed,edge,age;
    output Real wetted,advance,entry,emerged,wet,active;
  equation
    wet=if noEvent(height<=level) then 1 else 0;
    wetted=if noEvent(edge>0) then 0 else area;
    advance=abs(speed);
    entry=if noEvent(dt>0) then max(0,(area-lastArea)/max(dt,1e-12))/.35 else 0;
    emerged=if noEvent(edge>0 and wet<.5 and age>=0 and age<2.7) then age else -1;
    active=if noEvent(wetted>0 or emerged>=0) then 1 else 0;
  end SpraySection;

  model ParcelBudget "Accumulate fractional water volume across release samples"
    input Real previous,dt,flux,film,edge,bow,shoulder;
    output Real count,carry;
  protected
    Real volume,rate,total;
  equation
    volume=if noEvent(shoulder>0) then .000004 elseif noEvent(edge>0) then .0000025
      elseif noEvent(bow>0) then .000020 else .000011;
    rate=if noEvent(edge>0) then .23*film else flux;
    total=previous+min(if noEvent(shoulder>0) then 64 else 250,dt*max(0,rate)/volume);
    count=noEvent(floor(total));
    carry=total-count;
  end ParcelBudget;

  model ParcelSample "Deterministic draws for replay of sampled jets and film runoff"
    input Real seed,chooseSide;
    output Real fraction,side,a,b,c,d,e,f,positionSeed,nextSeed;
  protected
    Volume.Variate phase(seed=if noEvent(seed<0) then initialSeed else seed,restartCloud=0);
    Volume.Variate bank(seed=phase.nextSeed,restartCloud=0);
    Volume.Variate r1(seed=if noEvent(chooseSide>0) then bank.nextSeed else phase.nextSeed,restartCloud=0);
    Volume.Variate r2(seed=r1.nextSeed,restartCloud=0);
    Volume.Variate r3(seed=r2.nextSeed,restartCloud=0);
    Volume.Variate r4(seed=r3.nextSeed,restartCloud=0);
    Volume.Variate r5(seed=r4.nextSeed,restartCloud=0);
    Volume.Variate r6(seed=r5.nextSeed,restartCloud=0);
  equation
    fraction=phase.value;
    side=bank.value;
    a=r1.value;
    b=r2.value;
    c=r3.value;
    d=r4.value;
    e=r5.value;
    f=r6.value;
    positionSeed=r3.nextSeed;
    nextSeed=r6.nextSeed;
  end ParcelSample;

  model SectionDrop "Advect each parcel from the last sampled section to the current one"
    input Real oldX,oldY,oldZ,x,y,z,stamp,dt,c,s,speed,lateral,lift,level_m;
    input Real edge,bow,section,i,count,seed;
    output Real east,north,up,birth,ve,vn,vu,radius,level,clearance,visible,nextSeed;
  protected
    Real f,side,swirl,beam,travel,surge,interval;
    ParcelSample sampleSite(seed=seed,chooseSide=1-bow);
  equation
    f=(i+sampleSite.fraction)/max(1,count);
    side=if noEvent(bow>0) then (if noEvent(section<2) then 1 else -1)
      elseif noEvent(sampleSite.side<.5) then -1 else 1;
    swirl=side*(.35+sampleSite.a)*lateral;
    beam=if noEvent(bow>0) then side*sampleSite.b*.07 else (sampleSite.b-.5)*(if noEvent(edge>0) then .16 else .26);
    travel=(sampleSite.c-.5)*(if noEvent(edge>0) then .04 else .45);
    east=oldX+f*(x-oldX)-s*beam+c*travel;
    north=oldY+f*(y-oldY)+c*beam+s*travel;
    up=if noEvent(edge>0) then oldZ+f*(z-oldZ) else level_m+(if noEvent(bow>0) then .008 else .018);
    birth=stamp+f*dt;
    surge=speed*(.18+.20*sampleSite.d);
    interval=max(dt,1e-12);
    ve=if noEvent(edge>0) then (x-oldX)/interval else c*surge-s*swirl;
    vn=if noEvent(edge>0) then (y-oldY)/interval else s*surge+c*swirl;
    vu=if noEvent(edge>0) then (z-oldZ)/interval-.18 else (.45+sampleSite.e)*lift;
    radius=if noEvent(edge>0) then .007+.006*sampleSite.f elseif noEvent(bow>0)
      then .003+.009*sampleSite.f else .006+.013*sampleSite.f;
    level=level_m;
    clearance=if noEvent(edge>0) then .085 else .032;
    visible=if noEvent(up>level) then 1 else 0;
    nextSeed=if noEvent(up>level) then sampleSite.nextSeed else sampleSite.positionSeed
      "Only airborne drops consume the speed and radius draws";
  end SectionDrop;

  model ShoulderPoint "Transform the hull release line into the local water frame"
    input Real x,y,c,s,forward,across;
    output Real east,north;
  equation
    east=x+c*forward-s*across;
    north=y+s*forward+c*across;
  end ShoulderPoint;

  model ShoulderDrop "Spray from a measured hull jet, relative to the sampled free surface"
    input Real oldX,oldY,x,y,c,s,stamp,dt,axial,lateral,lift,i,count,seed;
    output Real east,north,rise,birth,ve,vn,vu,radius,clearance,nextSeed;
  protected
    Real f,along,across,forward,side;
    ParcelSample sampleSite(seed=seed,chooseSide=0);
  equation
    f=(i+sampleSite.fraction)/max(1,count);
    along=(sampleSite.a-.5)*.13;
    across=(sampleSite.b-.5)*.08;
    east=oldX+f*(x-oldX)+c*along-s*across;
    north=oldY+f*(y-oldY)+s*along+c*across;
    rise=.012;
    birth=stamp+dt*f;
    forward=axial*(.82+.36*sampleSite.c);
    side=lateral*(.76+.48*sampleSite.d);
    ve=c*forward-s*side;
    vn=s*forward+c*side;
    vu=lift*(.68+.78*sampleSite.e);
    radius=.0025+.0075*sampleSite.f;
    clearance=.032;
    nextSeed=sampleSite.nextSeed;
  end ShoulderDrop;

  model PontoonDrop "Ballistic launch from one shoulder of a pontoon"
    input Real side,c,s,x,y,z,stamp,dt,speed,axial,lateral,lift,i,count,seed;
    output Real east,north,up,birth,ve,vn,vu,radius,level,clearance,nextSeed,more;
  protected
    ParcelSample parcel(seed=seed,chooseSide=0);
    Real age,trail,forward,across,offset;
  equation
    age=dt*parcel.fraction;
    trail=age*speed+parcel.a*.48;
    forward=axial*(.5+parcel.b);
    across=lateral*(.25+.65*parcel.c);
    offset=(1-2*side)*(.038+.135*trail);
    east=x-c*trail-s*offset;
    north=y-s*trail+c*offset;
    up=z+.012;
    birth=stamp-age;
    ve=c*forward-s*across;
    vn=s*forward+c*across;
    vu=lift*(.35+.74*parcel.d);
    radius=.002+.005*parcel.e;
    level=z;
    clearance=.018;
    nextSeed=parcel.nextSeed;
    more=if noEvent(i+1+parcel.f<count) then 1 else 0
      "Trial for the next drop follows this parcel's six launch draws";
  end PontoonDrop;
  annotation(Documentation(info="<html><p>Spray comes from the committed waterline, displaced volume and exposed edges of a moving body. The host retains the previous sample and the fractional parcel budget for each section. A rewind or a gap longer than half a second starts a new release line.</p><p>Positions and speeds use east, north and up in metres and metres per second. Each release carries a birth time, radius, local water level and exposure duration into <a href=\"modelica://Rumoca.Rendering.VesselSpray\">VesselSpray</a>. The release models add no solver states to the vehicle.</p></html>"));
end SprayRelease;
