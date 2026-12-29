// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
package Patrol "Shared patrol routes in the east, north and up frame"
  model Routes "Harbor assignments and taxi display geometry"
    parameter String craft[3]={"sloop","motorboat","sub"};
    parameter Real routes[3,9]={{-3,-28,22,10,2.1,10,0,1,0},
      {25,-30,29,14,4.4,13,0,1,1},{17,-25,20,7,1.1,5,-5.5,0,0}}
      "Center, radii, cruise speed, orbit, height, surface and powered flags";
    parameter String phases[9]={"Launch pad","Taking off","Observing","Offering rope",
      "Taxi to committee boat","Lowering passenger","Returning to island","Landing","Parked"};
    parameter Real halfWidth=0.075, radius=0.005, bridleHeight=0.065;
    parameter Real padHeight=0.12, offeredLength=1.55, defaultLimit=12.7;
    parameter Integer segments=6, airbornePhase=2, padPhase=0, orbit=4;
    parameter Real firstLook=12;
    parameter Real tick=0.04, helmPeriod=0.1;
  end Routes;

  model FleetStart "Use the nearest five-minute fleet signal"
    input Real utc, countdown;
    output Real signalTime;
  equation
    signalTime=noEvent(300*floor((utc+countdown)/300+0.5));
  end FleetStart;

  model PatrolOrbit "A launch pose fixes the tangent of the initial ellipse"
    input Real centerEast, centerNorth, a, b, speed, height, surface;
    input Real slot, phase, offset, assigned, stamp, started;
    input Real placed, launchEast, launchNorth, launchHeight, launchYaw;
    output Real rate, angle, east, north, up, heading, targetEast, targetNorth;
  protected
    Real clock, originEast, originNorth, tangent, lookAhead;
  equation
    rate=speed/(0.5*(a+b));
    clock=max(0,stamp-started);
    tangent=atan2(-cos(launchYaw)/a,sin(launchYaw)/b);
    angle=noEvent(if placed>0 then tangent else slot*2.399963+phase)+clock*rate;
    originEast=noEvent(if assigned>0 then 105+68*offset else centerEast);
    originNorth=noEvent(if assigned>0 then 45 else centerNorth);
    east=noEvent(if placed>0 then launchEast+a*(cos(angle)-cos(tangent)) else originEast+a*cos(angle));
    north=noEvent(if placed>0 then launchNorth+b*(sin(angle)-sin(tangent)) else originNorth+b*sin(angle));
    up=noEvent(if placed>0 then launchHeight else height);
    heading=atan2(b*cos(angle),-a*sin(angle));
    lookAhead=2*rate*surface;
    targetEast=east+a*(cos(angle+lookAhead)-cos(angle));
    targetNorth=north+b*(sin(angle+lookAhead)-sin(angle));
  end PatrolOrbit;
end Patrol;
