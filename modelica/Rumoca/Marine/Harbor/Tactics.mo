within Rumoca.Marine.Harbor;
package Tactics "Ocean harbor sailing tactics: the island passage, right of way with powered traffic, and the guard boat"
  extends Rumoca.Marine.Sailing.SailingTactics;
  import Rumoca.Marine.Sailing.Shore;

  constant Real islandClearance=51 "Metres covering the island shoreline, nearshore rocks and hull clearance";

  function islandWaypoint "Take a tangent around the island when it blocks the passage to the mark"
    input Real position[2],heading,goal[2];
    output Real waypoint[2];
  protected
    Real relative[2],leg[2],closest[2],fraction,distance,bearing,offset,port,starboard,course;
  algorithm
    waypoint:=goal;
    relative:=Shore.islandCenter-position;
    leg:=goal-position;
    fraction:=max(0,min(1,relative*leg/max(1e-9,leg*leg)));
    closest:=relative-fraction*leg;
    // If already inside the clearance circle, a tangent lies abeam.
    // Keep an outward leg and route an inward leg back into open water.
    if relative*relative < (islandClearance+3)^2 then
      if leg*relative>=0 or (leg*relative)^2 < .25*(leg*leg)*(relative*relative) then
        waypoint:=position-relative;
      end if;
    elseif closest*closest < (islandClearance+3)^2 then
      distance:=sqrt(relative*relative);
      bearing:=atan2(relative[2],relative[1]);
      offset:=asin(min(1,(islandClearance+3)/max(1e-6,distance)))+.10;
      port:=bearing+offset;starboard:=bearing-offset;
      course:=if abs(wrap(port-heading))<abs(wrap(starboard-heading)) then port else starboard;
      waypoint:=position+max(20,distance)*{cos(course),sin(course)};
    end if;
  end islandWaypoint;

  function giveWay "Right of way for a potential collision with a moving vessel"
    input Real own[2],heading,speed,peer[9],upwind;
    input Boolean powered;
    output Boolean yield;
  protected
    Real relative[2],forward[2],otherForward[2],relativeSpeed[2],range,otherSpeed,ownTack,otherTack;
  algorithm
    relative:=peer[2:3]-own;
    range:=max(.01,sqrt(relative*relative));
    forward:={cos(heading),sin(heading)};
    otherForward:={cos(peer[4]),sin(peer[4])};
    otherSpeed:=sqrt(peer[5:6]*peer[5:6]);
    relativeSpeed:=peer[5:6]-speed*forward;
    if peer[9]>=2.5 then
      yield:=true;
    elseif speed>.35 and relative*otherForward>.383*range and relative*relativeSpeed<0 then
      yield:=true;
    elseif otherSpeed>.35 and relative*forward<-.383*range and relative*relativeSpeed<0 then
      yield:=false;
    elseif powered then
      yield:=peer[9]<1.5 or relative*{-forward[2],forward[1]}<0 or forward*otherForward<-.90;
    elseif peer[9]>1.5 then
      yield:=false;
    else
      ownTack:=sin(upwind-heading);
      otherTack:=sin(upwind-peer[4]);
      yield:=if ownTack*otherTack<0 then ownTack>0
        else relative*{cos(upwind),sin(upwind)}<0;
    end if;
  end giveWay;

  function collisionRisk "Predicted encounter clearance on a constant heading"
    input Real own[2],heading,speed,course,upwind,traffic[:,9];
    input Boolean powered;
    output Real risk;
  protected
    Real velocity[2],relative[2],delta[2],nearest[2],timeToClosest,room,lookAhead,gap;
    Boolean yield;
  algorithm
    risk:=0;
    velocity:=speed*{cos(course),sin(course)};
    relative:=Shore.islandCenter-own;
    timeToClosest:=max(0,min(15,relative*velocity/max(.04,velocity*velocity)));
    nearest:=relative-timeToClosest*velocity;
    if relative*velocity>0 and nearest*nearest<islandClearance^2 then
      risk:=max(risk,1+(islandClearance-sqrt(nearest*nearest))/islandClearance);
    end if;
    for i in 1:size(traffic,1) loop
      if traffic[i,1]>.5 then
        relative:=traffic[i,2:3]-own;
        if relative*relative<90^2 then
          yield:=giveWay(own,heading,speed,traffic[i,:],upwind,powered);
          room:=if traffic[i,9]>=3.5 then 4.5 elseif traffic[i,9]>=1.5 then 9 else 6;
          lookAhead:=if yield then 14 else 4.5;
          delta:=traffic[i,5:6]-velocity;
          timeToClosest:=max(0,min(lookAhead,-relative*delta/max(.04,delta*delta)));
          nearest:=relative+timeToClosest*delta;
          gap:=sqrt(nearest*nearest);
          if gap<room and relative*delta<0 then
            risk:=max(risk,.25+(room-gap)/room);
          end if;
        end if;
      end if;
    end for;
  end collisionRisk;

  function guardCourse "Reject collision courses after any helm planner proposes a bearing"
    input Real own[2],heading,speed,preferred,upwind,noGo,traffic[:,9];
    input Boolean powered=false;
    output Real course;
  protected
    constant Real offsets[17]={0,-.24,.24,-.48,.48,-.72,.72,-.96,.96,-1.22,1.22,-1.51,1.51,-1.94,1.94,-2.42,2.42};
    Real safeSpeed,risk,candidate,off,best,score;
  algorithm
    course:=preferred;
    safeSpeed:=max(.8,abs(speed));
    risk:=collisionRisk(own,heading,safeSpeed,course,upwind,traffic,powered);
    if risk>0 then
      best:=-1e8;
      for i in 1:size(offsets,1) loop
        off:=wrap(preferred+offsets[i]-upwind);
        candidate:=upwind+(if abs(off)<noGo then (if off>=0 then noGo else -noGo) else off);
        risk:=collisionRisk(own,heading,safeSpeed,candidate,upwind,traffic,powered);
        score:=-20*risk-abs(wrap(candidate-preferred))-.40*abs(wrap(candidate-heading))
          -(if offsets[i]>0 then .01 else 0);
        if score>best then
          best:=score;course:=candidate;
        end if;
      end for;
    end if;
  end guardCourse;

  function guardRudder "Leave the policy in charge until its proposed track becomes unsafe"
    input Real own[2],heading,speed,yawRate,rudder,upwind,noGo,traffic[:,9];
    output Real angle;
  protected
    Real proposed,course,error;
  algorithm
    angle:=.54*rudder;
    proposed:=heading+.5*yawRate+.85*rudder;
    course:=guardCourse(own,heading,speed,proposed,upwind,noGo,traffic);
    error:=wrap(course-heading);
    if abs(wrap(course-proposed))>1e-6 then
      angle:=max(-.56,min(.56,1.35*error-.45*yawRate));
    end if;
  end guardRudder;

  function harborCourse "Sail towards the race target using shoreline and vessel clearance"
    input Real own[2],heading,speed,goal[2],upwind,wind,noGo,prior,traffic[:,9];
    output Real course;
  protected
    Real preferred,waypoint[2],planningTraffic[size(traffic,1),9];
  algorithm
    waypoint:=islandWaypoint(own,heading,goal);
    planningTraffic:=traffic;
    // Moving powered vessels are stand-on encounters for a sailing craft,
    // except while overtaking. The close-range guard still avoids them.
    for i in 1:size(traffic,1) loop
      if traffic[i,1]>.5 and traffic[i,9]>1.5 and traffic[i,9]<2.5 then
        planningTraffic[i,1]:=if giveWay(own,heading,max(.8,abs(speed)),traffic[i,:],upwind,false) then 1 else 0;
      end if;
    end for;
    preferred:=chooseCourse(own,heading,speed,waypoint,upwind,wind,noGo,prior,planningTraffic);
    course:=guardCourse(own,heading,speed,preferred,upwind,noGo,traffic);
  end harborCourse;
end Tactics;
