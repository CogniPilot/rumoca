within RumPakStd.Entities.Piccard;
package SurveyRoute "Follow the closest of two inspection circuits supplied by the mission"
  constant Integer stations=8;
  record Plan
    Real centres[2,2] "Selection centres in local east and north metres";
    Real first[stations,3] "First circuit in ENU metres";
    Real second[stations,3] "Second circuit in ENU metres";
  end Plan;

  function localCircuit "Short survey around the launch position when the world supplies no map"
    input Real origin[3];
    output Plan plan;
  algorithm
    plan.centres:=[origin[1],origin[2];origin[1],origin[2]];
    for i in 1:stations loop
      plan.first[i,:]:=origin+{2*sin(2*Modelica.Constants.pi*(i-1)/stations),
        2*(1-cos(2*Modelica.Constants.pi*(i-1)/stations)),0};
    end for;
    plan.second:=plan.first;
  end localCircuit;

  function stationReached
    input Real station[3], east, north, depth;
    output Boolean reached;
  algorithm
    reached:=abs(station[1]-east)<.32 and abs(station[2]-north)<.24 and abs(.29-depth-station[3])<.28;
  end stationReached;

  function nearestSite
    input Plan plan;
    input Real east,north;
    output Integer site;
  algorithm
    site:=if (east-plan.centres[1,1])^2+(north-plan.centres[1,2])^2
      <= (east-plan.centres[2,1])^2+(north-plan.centres[2,2])^2 then 1 else 2;
  end nearestSite;

  function station
    input Plan plan;
    input Integer site,index;
    output Real point[3];
  algorithm
    if site==2 then
      point:=plan.second[index,:];
    else
      point:=plan.first[index,:];
    end if;
  end station;

  function nearestStation
    input Plan plan;
    input Integer site;
    input Real east,north;
    output Integer index;
  protected
    Real best,d,p[3];
  algorithm
    index:=1;
    best:=Modelica.Constants.inf;
    for i in 1:stations loop
      p:=station(plan,site,i);
      d:=(p[1]-east)^2+(p[2]-north)^2;
      if d<best then
        best:=d;
        index:=i;
      end if;
    end for;
  end nearestStation;
  function advance
    input Plan plan;
    input Integer lastSite,lastStart,lastWaypoint;
    input Boolean lastDone,wasActive,active;
    input Real lastEntryEast,lastEntryNorth,east,north,estimatedEast,estimatedNorth,depth;
    output Integer site,start,waypoint;
    output Boolean done;
    output Real entryEast,entryNorth;
  algorithm
    site:=lastSite;
    start:=lastStart;
    waypoint:=lastWaypoint;
    done:=lastDone;
    entryEast:=lastEntryEast;
    entryNorth:=lastEntryNorth;
    if active and not wasActive then
      site:=nearestSite(plan,east,north);
      if site<>lastSite or lastDone then
        start:=nearestStation(plan,site,east,north);
        waypoint:=1;
        done:=false;
        entryEast:=east;
        entryNorth:=north;
      end if;
    elseif active and not done and stationReached(
        station(plan,site,1+mod(start+waypoint-2,stations)),estimatedEast,estimatedNorth,depth) then
      if waypoint<stations+1 then
        waypoint:=waypoint+1;
      else
        done:=true;
      end if;
    end if;
  end advance;
end SurveyRoute;
