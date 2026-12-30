// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
package AirTaxi "Guided RDD2 patrol, MicroDuck requests and a suspended pickup handle"

  model TaxiBid "Rank free aircraft by three-dimensional range to a caller"
    input Real east, north, height, beakX, beakY, beakZ;
    input Real called, unavailable, assigned, busy;
    output Real eligible, distance;
  equation
    distance=sqrt((east-beakX)^2+(north-beakY)^2+(height-beakZ)^2);
    eligible=noEvent(if called>0 and unavailable<=0 and assigned<=0 and busy<=0 and distance<=90 then 1 else 0);
  end TaxiBid;

  model TaxiStart "Initial pose and observation deadline, before any saved state is restored"
    input Real stamp, homeZ, padHeight, firstLook, airborne, airbornePhase, padPhase;
    output Real padZ, nextLook, phase;
  equation
    padZ=homeZ+padHeight;
    nextLook=stamp+firstLook;
    phase=noEvent(if airborne>0 then airbornePhase else padPhase);
  end TaxiStart;

  model TaxiClock "Limit the towing aircraft to one communication step ahead of the rider"
    input Real requested, previous, coupled, phase, flight, rider, riderNow, tick;
    output Real stamp, duration;
  protected
    Real limit;
  equation
    limit=flight+riderNow-rider+tick;
    stamp=noEvent(if coupled>0 and phase>3.5 and phase<5.5 then max(previous,min(requested,limit)) else requested);
    duration=min(0.5,max(0,stamp-previous));
  end TaxiClock;

  model TaxiStep "Take one guidance tick, including a fractional final step"
    input Real stamp, remaining, tick;
    output Real dt, now, rest;
  equation
    dt=noEvent(if remaining>1e-8 then min(tick,remaining) else 0);
    now=stamp-remaining+dt;
    rest=remaining-dt;
  end TaxiStep;

  model TaxiSequence "Accept a call at a pad or in flight and rotate the observation target"
    input Real phase, stamp, launched, entered, nextLook, occupied, called;
    output Real mode, accept, age, sinceLaunch, launchTime, advanceTarget, lookTime, offering;
  protected
    Real relaunch, dispatched, watching;
  equation
    age=stamp-entered;
    accept=noEvent(if occupied<=0 and called>0 then 1 else 0);
    relaunch=noEvent(if phase<0.5 or phase>6.5 then accept else 0);
    dispatched=noEvent(if relaunch>0 then 1 elseif accept>0 and abs(phase-1)>0.5 then 3 else phase);
    mode=noEvent(if dispatched<0.5 and age>=1.5 then 1 else dispatched);
    offering=noEvent(if abs(mode-3)<0.5 then 1 else 0);
    launchTime=noEvent(if relaunch>0 then stamp else launched);
    sinceLaunch=stamp-launchTime;
    watching=noEvent(if abs(mode-2)<0.5 and sinceLaunch<180 then 1 else 0);
    advanceTarget=noEvent(if stamp>=nextLook then watching else 0);
    lookTime=noEvent(if advanceTarget>0 then stamp+15 else nextLook);
  end TaxiSequence;

  model TaxiPickup "Place the crossbar for a resting beak or the ground-pick jaw posture"
    input Real beakX, beakY, beakZ, beakHeight, oriented, yaw;
    input Real prior, priorX, priorY, ready, available;
    output Real centerX, centerY, centerZ, axisX, axisY, valid, refresh;
  protected
    Real c, s, gap;
  equation
    c=cos(yaw);
    s=sin(yaw);
    centerX=beakX-0.038*c*oriented;
    centerY=beakY-0.038*s*oriented;
    centerZ=beakZ-beakHeight+noEvent(if oriented>0 then 0.024 else 0.067);
    axisX=noEvent(if oriented>0 then -s else 1);
    axisY=noEvent(if oriented>0 then c else 0);
    gap=sqrt((beakX-priorX)^2+(beakY-priorY)^2);
    valid=noEvent(if prior>0 and gap>1.8 then 0 else available);
    refresh=noEvent(if prior<=0 or ready>0 then valid else 0);
  end TaxiPickup;

  model TaxiLine "Static deflection of one stretched segment, accumulated from the end mass up"
    input Real first, length, segments, windX, windY, priorWeight, priorDrag, priorX, priorY, priorZ;
    output Real weight, drag, x, y, z;
  protected
    Real span, speed, horizontal, tension, stretched;
  equation
    span=length/segments;
    speed=sqrt(windX*windX+windY*windY);
    weight=noEvent(if first>0 then 0.05*9.80665 else priorWeight)+(0.025*span+0.002)*9.80665;
    drag=noEvent(if first>0 then 0.66*0.002*speed else priorDrag)+0.66*0.006*span*speed;
    horizontal=drag*speed;
    tension=sqrt(horizontal*horizontal+weight*weight);
    stretched=span+tension/1000;
    x=priorX+stretched*drag*windX/tension;
    y=priorY+stretched*drag*windY/tension;
    z=priorZ-stretched*weight/tension;
  end TaxiLine;

  model TaxiGrip "Closest jaw contact on the finite crossbar"
    input Real x, y, z, axisX, axisY, axisZ, beakX, beakY, beakZ, halfWidth;
    output Real offset, contact;
  protected
    Real projected, gap;
  equation
    projected=(beakX-x)*axisX+(beakY-y)*axisY+(beakZ-z)*axisZ;
    offset=max(-halfWidth,min(halfWidth,projected));
    gap=sqrt((beakX-(x+offset*axisX))^2+(beakY-(y+offset*axisY))^2+(beakZ-(z+offset*axisZ))^2);
    contact=noEvent(if gap<=0.022 then 1 else 0);
  end TaxiGrip;

  model TaxiOffer "Stay above the pickup site and pay out the line when stable"
    input Real east, north, height, speed, pickupX, pickupY, pickupZ, driftX, driftY, driftZ;
    input Real centerX, centerY, centerZ, tipSpeed, rope, length, grab, contact;
    output Real goalX, goalY, goalZ, paid, ready, attach;
  protected
    Real distance, gap;
  equation
    goalX=pickupX-driftX;
    goalY=pickupY-driftY;
    goalZ=pickupZ-driftZ;
    distance=sqrt((east-goalX)^2+(north-goalY)^2+(height-goalZ)^2);
    gap=sqrt((centerX-pickupX)^2+(centerY-pickupY)^2+(centerZ-pickupZ)^2);
    paid=noEvent(if rope>0 or (distance<0.075 and speed<0.15) then length else 0);
    ready=noEvent(if rope>1.48 and gap<0.018 and tipSpeed<0.18 then 1 else 0);
    attach=noEvent(if rope>1.48 and grab>0 then contact else 0);
  end TaxiOffer;

  model TaxiMission "Select a waypoint and commit one phase transition per guidance step"
    input Real phase, stamp, entered;
    input Real mode, age, sinceLaunch, occupied, releaseRider, supported, beakHeight;
    input Real east, north, height, homeX, homeY, homeZ, deckX, deckY, deckZ, padHeight;
    input Real targetX, targetY, targetZ, length, offerX, offerY, offerZ, paid, valid, attach;
    input Real lineX, lineY, lineZ, grip, axisX, axisY;
    output Real goalX, goalY, goalZ, speed, requested, look, nextPhase, drop, park, nextEntered;
  protected
    Real climb, observe, offer, transit, lower, returnHome, land;
    Real cruise, lift, aimX, aimY, aimZ, distance, deckGap, arrival;
  equation
    climb=noEvent(if abs(mode-1)<0.5 then 1 else 0);
    observe=noEvent(if abs(mode-2)<0.5 then 1 else 0);
    offer=noEvent(if abs(mode-3)<0.5 then 1 else 0);
    transit=noEvent(if abs(mode-4)<0.5 then 1 else 0);
    lower=noEvent(if abs(mode-5)<0.5 then 1 else 0);
    returnHome=noEvent(if abs(mode-6)<0.5 then 1 else 0);
    land=noEvent(if abs(mode-7)<0.5 then 1 else 0);
    cruise=max(homeZ+4.5,6.5);
    lift=noEvent(if height<cruise-0.18 and age<18 then 1 else 0);
    look=noEvent(if sinceLaunch<180 then observe else 0);
    aimX=noEvent(if lift>0 then east else deckX);
    aimY=noEvent(if lift>0 then north else deckY);
    aimZ=noEvent(if lift>0 then cruise else max(cruise,deckZ+3));
    goalX=noEvent(if climb+returnHome+land>0 then homeX
      elseif look>0 then targetX+3*cos(sinceLaunch*0.23)
      elseif offer*valid>0 then offerX elseif transit>0 and releaseRider<=0 then aimX
      elseif lower>0 and releaseRider<=0 then deckX-lineX-grip*axisX else east);
    goalY=noEvent(if climb+returnHome+land>0 then homeY
      elseif look>0 then targetY+3*sin(sinceLaunch*0.23)
      elseif offer*valid>0 then offerY elseif transit>0 and releaseRider<=0 then aimY
      elseif lower>0 and releaseRider<=0 then deckY-lineY-grip*axisY else north);
    goalZ=noEvent(if climb+returnHome>0 then cruise elseif land>0 then homeZ+padHeight
      elseif look>0 then max(cruise,targetZ+3.5)
      elseif offer*valid>0 then offerZ elseif transit>0 and releaseRider<=0 then aimZ
      elseif lower>0 and releaseRider<=0 then deckZ+beakHeight-lineZ else height);
    speed=noEvent(if offer*valid>0 then 1.6
      elseif transit>0 and releaseRider<=0 then (if age<2 then 0.12 elseif age<9 then 0.55 else 1.45)
      elseif lower>0 and releaseRider<=0 then 0.65 elseif land>0 then 0.8 else 3.2);
    requested=noEvent(if transit+lower>0 then length elseif offer*valid>0 then paid else 0);
    distance=sqrt((goalX-east)^2+(goalY-north)^2+(goalZ-height)^2);
    deckGap=sqrt((deckX-east)^2+(deckY-north)^2);
    arrival=noEvent(if lower>0 and distance<0.085 and supported>0 then 1 else 0);
    park=noEvent(if land>0 and distance<0.025 then 1 else 0);
    drop=noEvent(if offer>0 and valid<=0 or (transit+lower>0 and releaseRider>0) then 1 else arrival);
    nextPhase=noEvent(if climb>0 and distance<0.22 then (if occupied>0 then 3 else 2)
      elseif observe>0 and look<=0 then 6 elseif offer>0 and valid<=0 then 2
      elseif offer*attach>0 then 4 elseif drop>0 then 6
      elseif transit>0 and age>=2 and deckGap<0.25 and distance<0.28 then 5
      elseif returnHome>0 and distance<0.28 then 7 elseif park>0 then 8 else mode);
    nextEntered=noEvent(if abs(phase-mode)>0.5 or abs(mode-nextPhase)>0.5 then stamp else entered);
  end TaxiMission;

  model TaxiMotion "Acceleration-limited motion and bounded winch rate"
    input Real east, north, height, ve, vn, vu, goalX, goalY, goalZ, speed;
    input Real rope, requested, dt, phase, park;
    output Real nextEast, nextNorth, nextHeight, nextVe, nextVn, nextVu;
    output Real ax, ay, az, paid, attached, cableActive;
  protected
    Real dx, dy, dz, scale, dvx, dvy, dvz, limit, gain;
  equation
    attached=noEvent(if phase>3.5 and phase<5.5 then 1 else 0);
    paid=rope+max(-dt*1.2,min(dt*0.85,requested-rope));
    dx=goalX-east;
    dy=goalY-north;
    dz=goalZ-height;
    scale=min(1.5,speed/max(0.001,sqrt(dx*dx+dy*dy+dz*dz)));
    dvx=(1-park)*(dx*scale-ve);
    dvy=(1-park)*(dy*scale-vn);
    dvz=(1-park)*(dz*scale-vu);
    limit=noEvent(if attached>0 then 0.8 else 2.8);
    gain=min(1,limit*dt/max(1e-8,sqrt(dvx*dvx+dvy*dvy+dvz*dvz)));
    nextVe=(1-park)*ve+gain*dvx;
    nextVn=(1-park)*vn+gain*dvy;
    nextVu=(1-park)*vu+gain*dvz;
    nextEast=noEvent(if park>0 then goalX else east+dt*nextVe);
    nextNorth=noEvent(if park>0 then goalY else north+dt*nextVn);
    nextHeight=noEvent(if park>0 then goalZ else height+dt*nextVu);
    ax=dvx*gain/dt;
    ay=dvy*gain/dt;
    az=dvz*gain/dt;
    cableActive=noEvent(if paid>0 then 1 else 0);
  end TaxiMotion;

  model TaxiAttitude "Follow the velocity or observation target and align collective thrust with acceleration"
    input Real dt, phase, attached, lift, ax, ay, az, ve, vn, look, east, north, targetX, targetY;
    input Real motor, heading, roll, pitch;
    output Real nextMotor, nextHeading, nextRoll, nextPitch, yawRate;
  protected
    Real blend, vertical, demand, target, bearing, track, error, rate, c, s, bank, tilt;
  equation
    blend=1-exp(-dt/0.18);
    vertical=9.80665+az+attached*lift/2;
    demand=757.353*sqrt(sqrt(ax*ax+ay*ay+vertical*vertical)/9.80665);
    target=noEvent(if phase>0 and phase<8 then min(1100,demand) else 0);
    nextMotor=motor+blend*(target-motor);
    bearing=atan2(targetY-north,targetX-east);
    track=atan2(vn,ve);
    error=noEvent(if look>0 then bearing else track)-heading;
    rate=atan2(sin(error),cos(error))/dt;
    yawRate=noEvent(if look>0 or ve*ve+vn*vn>0.01 then max(-1.8,min(1.8,rate)) else 0);
    nextHeading=heading+dt*yawRate;
    c=cos(nextHeading);
    s=sin(nextHeading);
    bank=atan2(s*ax-c*ay,9.81);
    tilt=atan2(c*ax+s*ay,9.81);
    nextRoll=roll+blend*(bank-roll);
    nextPitch=pitch+blend*(tilt-pitch);
  end TaxiAttitude;

  model TaxiTip "Read the end mass and grasp point in world coordinates"
    input Real east, north, height, ve, vn, vu, x, y, z, vx, vy, vz;
    input Real axisX, axisY, axisZ, grip;
    output Real centerX, centerY, centerZ, tipX, tipY, tipZ, tipVx, tipVy, tipVz, speed, tipSpeed;
  equation
    centerX=east+x;
    centerY=north+y;
    centerZ=height+z;
    tipX=centerX+grip*axisX;
    tipY=centerY+grip*axisY;
    tipZ=centerZ+grip*axisZ;
    tipVx=ve+vx;
    tipVy=vn+vy;
    tipVz=vu+vz;
    speed=sqrt(ve*ve+vn*vn+vu*vu);
    tipSpeed=sqrt(tipVx^2+tipVy^2+tipVz^2);
  end TaxiTip;

  model TaxiCableAxis "Express one component of the jaw and wind in the moving anchor frame"
    input Real wind, position, velocity, beak, beakRate, dt, grip, axis;
    output Real relativeWind, jaw, jawVelocity;
  equation
    relativeWind=wind-velocity;
    jaw=beak-position+dt*velocity-grip*axis;
    jawVelocity=beakRate-velocity;
  end TaxiCableAxis;
end AirTaxi;
