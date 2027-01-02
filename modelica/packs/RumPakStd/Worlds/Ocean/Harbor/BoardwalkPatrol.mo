// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
package BoardwalkPatrol "Closed boardwalk trail, chorus positions and walking or roller commands"
  model WalkEdge "Fold a closed trail edge into the route length and mean position"
    input Real x, y, nextX, nextY, count, offset, sumX, sumY;
    output Real dx, dy, size, length, centerX, centerY;
  equation
    dx=nextX-x;
    dy=nextY-y;
    size=sqrt(dx*dx+dy*dy);
    length=offset+size;
    centerX=sumX+x/count;
    centerY=sumY+y/count;
  end WalkEdge;

  model WalkOffset "Wrap progress in either direction on the closed trail"
    input Real progress, length;
    output Real along;
  equation
    along=noEvent(progress-length*floor(progress/length));
  end WalkOffset;

  model WalkPoint "Lateral displacement to the left of the trail"
    input Real along, lane, offset, x, y, dx, dy, size;
    output Real east, north;
  protected
    Real fraction;
  equation
    fraction=(along-offset)/size;
    east=x+fraction*dx-lane*dy/size;
    north=y+fraction*dy+lane*dx/size;
  end WalkPoint;

  model WalkNearest "Closest location on the bounded edge"
    input Real east, north, offset, x, y, dx, dy, size;
    output Real progress, distance;
  protected
    Real rx, ry, fraction;
  equation
    rx=east-x;
    ry=north-y;
    fraction=max(0,min(1,(rx*dx+ry*dy)/(size*size)));
    distance=sqrt((rx-fraction*dx)^2+(ry-fraction*dy)^2);
    progress=offset+fraction*size;
  end WalkNearest;

  model WalkSchedule "Stagger walkers and vary the duration and spacing of glances"
    input Real slot, stamp, draw;
    output Real startOffset, firstLook, nextLook, until;
  equation
    startOffset=1.4+0.72*(slot-1);
    firstLook=7+5*draw;
    nextLook=stamp+12+12*draw;
    until=stamp+2.5+2.5*draw;
  end WalkSchedule;

  model WalkChorus "Hold the original approach side and fan out around the caller"
    input Real singerGap, singerUp, up, singerAlong, progress, length, priorSide;
    input Real slot, ranked, rank;
    output Real join, side, seat, lane, waypoint;
  protected
    Real delta, gap, assigned, remaining, shortWay;
  equation
    join=noEvent(if singerGap<1.3 and abs(singerUp-up)<0.8 then 1 else 0);
    delta=progress-singerAlong;
    gap=noEvent(delta-length*floor(delta/length+0.5));
    side=noEvent(if abs(priorSide)>0 then priorSide elseif gap<0 then -1 else 1);
    assigned=noEvent(if ranked>0 then rank else max(0,slot-1));
    seat=singerAlong+side*(0.45+0.50*assigned);
    lane=noEvent(if assigned-2*floor(assigned/2)>0 then -0.17 else 0.17)*side;
    remaining=seat-progress;
    shortWay=noEvent(remaining-length*floor(remaining/length+0.5));
    waypoint=progress+max(-0.4,min(0.4,shortWay));
  end WalkChorus;

  model WalkApproach "Face the caller at the assigned seat and wait at most 1.2 seconds"
    input Real east, north, heading, goalX, goalY, seatX, seatY, singerX, singerY, stamp, seatedAt, rollers;
    output Real arrived, sit, speed, error;
  protected
    Real toSeat, facing, command;
  equation
    toSeat=atan2(goalY-north,goalX-east)-heading;
    facing=atan2(singerY-north,singerX-east)-heading;
    arrived=noEvent(if (seatX-east)^2+(seatY-north)^2<0.04 then 1 else 0);
    command=noEvent(if arrived>0 then facing else toSeat);
    error=atan2(sin(command),cos(command));
    sit=noEvent(if arrived>0 and (abs(error)<0.35 or stamp-seatedAt>=1.2) then 1 else 0);
    speed=noEvent(if arrived>0 or abs(error)>=0.62 then 0 elseif rollers>0 then 0.16 else 0.24);
  end WalkApproach;

  model WalkLook "Pause facing the sea only while close to the trail"
    input Real east, north, centerX, centerY, heading, gap, progress, stamp, nextLook;
    input Real looking, priorHeading, priorExpiry, waiting, until;
    output Real bearing, expires, error, hold, releaseLook, watch, waypoint;
  protected
    Real outward, beginLook, active;
  equation
    outward=atan2(north-centerY,east-centerX);
    beginLook=noEvent(if looking<=0 and stamp>=nextLook and gap<0.2 then 1 else 0);
    active=max(looking,beginLook);
    bearing=noEvent(if beginLook>0 then outward else priorHeading);
    expires=noEvent(if beginLook>0 then stamp+10 else priorExpiry);
    error=atan2(sin(bearing-heading),cos(bearing-heading));
    hold=noEvent(if active>0 and abs(error)<0.2 and waiting<=0 then 1 else 0);
    watch=noEvent(if gap<0.43 and stamp<expires and (waiting<=0 or stamp<until) then active else 0);
    releaseLook=active-watch;
    waypoint=progress+0.48;
  end WalkLook;

  model WalkFollow "Slow rollers when returning to the trail"
    input Real east, north, heading, goalX, goalY, gap, rollers;
    output Real speed, error;
  protected
    Real turn;
  equation
    turn=atan2(goalY-north,goalX-east)-heading;
    error=atan2(sin(turn),cos(turn));
    speed=noEvent(if abs(error)>=0.58 then 0 elseif rollers<=0 then 0.30 elseif gap<0.32 then 0.21 else 0.12);
  end WalkFollow;

  model WalkDrive "Brake passive rollers using a filtered measurement of the body twist"
    input Real east, north, heading, lastX, lastY, lastHeading, stamp, lastStamp, forward, yawRate;
    input Real speed, error, rollers;
    output Real nextForward, nextRate, surge, yaw;
  protected
    Real alpha, step, measured, turn, steering, dt;
  equation
    dt=stamp-lastStamp;
    step=noEvent(if dt>0 then dt else 1);
    alpha=1-exp(-step/0.14);
    measured=((east-lastX)*cos(heading)+(north-lastY)*sin(heading))/step;
    turn=atan2(sin(heading-lastHeading),cos(heading-lastHeading));
    nextForward=noEvent(if dt>0 then forward+(measured-forward)*alpha else 0);
    nextRate=noEvent(if dt>0 then yawRate+(turn/step-yawRate)*alpha else 0);
    steering=noEvent(if abs(error)<0.045 then 0 else max(-1.4,min(1.4,3*error)));
    surge=noEvent(if rollers>0 then max(-0.5,min(0.6,3.2*(speed-nextForward))) else speed);
    yaw=noEvent(if rollers>0 then max(-0.3,min(0.3,0.82*error-0.22*nextRate)) else steering);
  end WalkDrive;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.BoardwalkPatrol.WalkOffset\">WalkOffset</a>
wraps distance along a closed trail of positive length. For a 20 m loop, progress of
−1 m gives the same position along the trail as 19 m.</p>
<p>Pass the distance to
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.BoardwalkPatrol.WalkPoint\">WalkPoint</a>
for the containing edge. Give a nonzero edge length. A positive lane offset moves the
point left as seen by a walker facing along the edge.</p>
</html>"));
end BoardwalkPatrol;
