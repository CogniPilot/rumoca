// SPDX-License-Identifier: Apache-2.0
within Rumoca.Marine.Sailing;
partial model CourseScoring "Five-minute starts, gate crossings and ordered mark rounding from a boat and observed course"
  parameter Real scorePeriod(unit="s",min=Modelica.Constants.small)=.05;
  parameter Integer buoyCapacity=8;
  parameter Boolean rollingStarts=true "Offer another start every five minutes after the signal";
  final parameter Integer legCapacity=32;
  input Real courseBuoyCount=0;
  input Real courseLength=0;
  input Real courseRoute[legCapacity,3]=zeros(legCapacity,3)
    "Leg kind (1 port, -1 starboard, 2 gate) followed by one or two one-based mark indices";
  input Real courseFinish[2]={1,buoyCapacity+1}
    "One-based finish-line indices in port-to-starboard crossing order";
  input Real utc "Session time or a common absolute clock in seconds";
  input Real finishAllowed=1 "Zero while the racer owes a turn penalty";
  input Real raceStart=0 "First scheduled start in the same clock as utc";
  input Real east,north;
  parameter Real windBearing=atan2(4,10) "Direction the prevailing wind travels, counterclockwise from east";
  parameter Real gateEast=-10,gateNorth=-6.5,lineLength=40,legLength=200,zone=18
    "Length in metres of each mark's outside scoring gate";
  final parameter Real upE=-cos(windBearing),upN=-sin(windBearing);
  final parameter Real rightE=upN,rightN=-upE "Starboard when facing the wind";
  output Real pinEast,pinNorth,committeeEast,committeeNorth,markEast[2],markNorth[2];
  input Real racerState[11](each start=0) "Enabled, yaw, roll, pitch, elevation, EN velocity, yaw rate, vertical speed and roll/pitch rates";
  input Real hullStations[7],hullWidths[7],hullOffset;
  final parameter Real laidE[4]={gateEast-rightE*lineLength/2,gateEast+legLength*upE,
    gateEast+legLength*(upE/2-sqrt(3.0)*rightE/2),gateEast+rightE*lineLength/2};
  final parameter Real laidN[4]={gateNorth-rightN*lineLength/2,gateNorth+legLength*upN,
    gateNorth+legLength*(upN/2-sqrt(3.0)*rightN/2),gateNorth+rightN*lineLength/2};
  Real gateCenter[2],lineRight[2],lineUp[2],span;
  output Real startGateEnds[2,2] "Horizontal projections of the pin apex and the committee flagstaff head, in ENU";
  Real gateVector[2];
  function hullAxes = Rumoca.Marine.Sailing.HullContact.hullAxes;

  function roundingApproach "Approach/departure targets and current coordinates in the mark gate frame"
    input Real position[2],mark[2],incoming[2],outgoing[2];
    output Real approach[2],departure[2],gatePosition[2];
  protected Real away[2],tangent[2],relative[2];
  algorithm
    away:=2*mark-incoming-outgoing;away:=away/max(.01,sqrt(away*away));
    tangent:={-away[2],away[1]};relative:=position-mark;
    // Approach outside the hull clearance, then turn early enough that
    // momentum carries the boat through the middle of the scoring segment.
    approach:=mark+9*away-14*tangent;
    departure:=mark+7.5*away+14*tangent;
    gatePosition:={relative*away,relative*tangent};
  end roundingApproach;

  function roundingCoordinates "Course geometry as one coordinate array"
    input Real position[2],mark[2],incoming[2],outgoing[2];
    output Real result[3,2];
  protected
    Real approach[2],departure[2],localPosition[2];
  algorithm
    (approach,departure,localPosition) := roundingApproach(position, mark, incoming, outgoing);
    result := {approach,departure,localPosition};
  end roundingCoordinates;
  function passedToPort "Cross the outside angle bisector counterclockwise"
    input Real previous[2],position[2],mark[2],incoming[2],outgoing[2],limit;
    output Boolean crossedGate;
  protected
    Real outside[2],before[2],after[2],oldSide,newSide,portion,distance;
  algorithm
    outside:=2*mark-incoming-outgoing;
    outside:=outside/max(1e-9,sqrt(outside*outside));
    before:=previous-mark;
    after:=position-mark;
    oldSide:=outside[1]*before[2]-outside[2]*before[1];
    newSide:=outside[1]*after[2]-outside[2]*after[1];
    crossedGate:=false;
    if oldSide<=0 and newSide>0 then
      portion:=-oldSide/(newSide-oldSide);
      distance:=outside*((1-portion)*before+portion*after);
      crossedGate:=distance>.70 and distance<=limit;
    end if;
  end passedToPort;
  function coursePoint "Position of a buoy or the committee deck"
    input Real points[:,:],index;
    output Real point[2];
  algorithm
    point:=points[min(size(points,1),max(1,integer(index))),:];
  end coursePoint;
  function legGeometry
    input Real points[:,:],leg[3];
    output Real point[2];
  algorithm
    point:=coursePoint(points,leg[2]);
    if leg[1]==2 then point:=.5*(point+coursePoint(points,leg[3]));end if;
  end legGeometry;
  function legDirection
    input Real position[2],mark[2],incoming[2],outgoing[2],side;
    output Real approach[2],exit[2],gate[2];
  protected
    Real away[2],tangent[2],entryLine[2],nextLine[2],relative[2];
  algorithm
    entryLine:=mark-incoming;nextLine:=mark-outgoing;
    away:=entryLine/max(.01,sqrt(entryLine*entryLine))+nextLine/max(.01,sqrt(nextLine*nextLine));
    if away*away<1e-4 then away:=side*{entryLine[2],-entryLine[1]};end if;
    away:=away/max(.01,sqrt(away*away));
    tangent:=side*{-away[2],away[1]};relative:=position-mark;
    approach:=mark+12*away-11*tangent;exit:=mark+12*away+11*tangent;
    gate:={relative*away,relative*tangent};
  end legDirection;
  function routeCrossing
    input Real prior[2],position[2],points[:,:],leg[3],before[2],after[2],radius;
    input Boolean active;
    output Boolean crossed;
  protected
    Real left[2],right[2],direction[2],normal[2],oldSide,newSide,portion,intersection[2],delta[2],
      unusedEntry[2],unusedExit[2],oldGate[2],newGate[2];
  algorithm
    crossed:=false;
    if not active then return;end if;
    left:=coursePoint(points,leg[2]);
    if leg[1]==2 then
      right:=coursePoint(points,leg[3]);direction:=right-left;
      normal:={-direction[2],direction[1]};
      oldSide:=(prior-left)*normal;newSide:=(position-left)*normal;
      if oldSide<=0 and newSide>0 then
        portion:=-oldSide/(newSide-oldSide);
        intersection:=prior+portion*(position-prior);
        delta:=intersection-left;
        crossed:=delta*direction>=0 and delta*direction<=direction*direction;
      end if;
    else
      (unusedEntry,unusedExit,oldGate):=legDirection(prior,left,before,after,leg[1]);
      (unusedEntry,unusedExit,newGate):=legDirection(position,left,before,after,leg[1]);
      if oldGate[2]<=0 and newGate[2]>0 then
        portion:=-oldGate[2]/(newGate[2]-oldGate[2]);
        crossed:=oldGate[1]+portion*(newGate[1]-oldGate[1])>.70 and oldGate[1]+portion*(newGate[1]-oldGate[1])<=radius;
      end if;
    end if;
  end routeCrossing;
  function routeGeometry
    input Real position[2],points[:,:],route[:,:],length,leg,start[2],finish[2];
    output Real target[2],entry[2],exit[2],gate[2];
  protected
    Integer k,n;
    Real current[3],before[2],after[2],gateVector[2];
  algorithm
    target:=zeros(2);entry:=zeros(2);exit:=zeros(2);gate:=zeros(2);
    if length<1 then return;end if;
    n:=size(route,1);k:=min(n,max(1,integer(leg)));
    current:=route[k,:];
    target:=legGeometry(points,current);
    if current[1]>1.5 then
      gateVector:=coursePoint(points,current[3])-coursePoint(points,current[2]);
      entry:=target+15*{-gateVector[2],gateVector[1]}/max(.01,sqrt(gateVector*gateVector));
      exit:=entry;
    else
      before:=if k<=1 then start else legGeometry(points,route[k-1,:]);
      after:=if k>=length then finish else legGeometry(points,route[min(n,k+1),:]);
      (entry,exit,gate):=legDirection(position,target,before,after,current[1]);
    end if;
  end routeGeometry;

  function routeCoordinates "Course geometry as one coordinate array"
    input Real position[2],points[:,:],route[:,:],length,leg,start[2],finish[2];
    output Real result[4,2];
  protected
    Real target[2],approach[2],departure[2],localPosition[2];
  algorithm
    (target,approach,departure,localPosition) := routeGeometry(position, points, route, length, leg, start, finish);
    result := {target,approach,departure,localPosition};
  end routeCoordinates;
  output Real countdown,nextStart "Seconds to the next signal, and that signal on the UTC clock";
  output Real pilotTarget[2] "Approach, round to port, and cross the finish";
  discrete output Integer stage(start=0,fixed=true) "0 prestart, 1 start open, 2/3 marks, 4 finish, 5 finished";
  discrete Boolean roundingReady(start=false,fixed=true);
  discrete Boolean finishReady(start=false,fixed=true);
  Real markApproach[2],markDeparture[2],markPosition[2],roundingData[3,2];
  discrete output Integer courseLeg(start=1,fixed=true);
  output Real finishGateEnds[2,2],finishCenter[2],finishUp[2],courseActiveTarget[2];
  Real points[buoyCapacity+1,2],legTarget[2],routeApproach[2],routeExit[2],routePosition[2],routeData[4,2];
  Real finishVector[2],finishSpan,finishAcross,finishAlong;
  discrete Real lastFinishAcross(start=0,fixed=true),lastFinishAlong(start=0,fixed=true);
  discrete Boolean legCross(start=false,fixed=true);
  discrete output Real elapsed(start=0,fixed=true);
  discrete output Real lapTime(start=0,fixed=true) "Time from the boat crossing the start until it crosses the finish";
  discrete output Real earlyStart(start=0,fixed=true) "One when the whole hull must return to the prestart side";
  discrete output Real finishUtc(start=0,fixed=true);
  output Real heatStart "Scheduled start of the scored heat";
  discrete Real crossed(start=0,fixed=true);
  Real along,across,frontAlong;
  Real axes[3,3],projectedFore,projectedPort;
  discrete Real lastAcross(start=0,fixed=true),lastFront(start=0,fixed=true),lastUtc(start=0,fixed=true);
  discrete Real heat(start=-1,fixed=true),started(start=0,fixed=true);
  discrete Boolean startReady(start=false,fixed=true);
  discrete Real lastEast(start=0,fixed=true),lastNorth(start=0,fixed=true);
  Real fleetHeat;
  discrete Real startFraction,finishFraction,startedUtc,finishedUtc,lastSchedule(start=0,fixed=true);
  discrete Boolean startCross,finishCross,scheduleChanged;
equation
  gateCenter=.5*(startGateEnds[1,:]+startGateEnds[2,:]);
  gateVector=startGateEnds[2,:]-startGateEnds[1,:];
  span=max(.01,sqrt(gateVector*gateVector));
  finishGateEnds[1,:]=if (buoyCapacity>3 and courseBuoyCount>.5) then coursePoint(points,courseFinish[1]) else startGateEnds[2,:];
  finishGateEnds[2,:]=if (buoyCapacity>3 and courseBuoyCount>.5) then coursePoint(points,courseFinish[2]) else startGateEnds[1,:];
  finishCenter=.5*(finishGateEnds[1,:]+finishGateEnds[2,:]);
  finishVector=finishGateEnds[2,:]-finishGateEnds[1,:];
  finishSpan=max(.01,sqrt(finishVector*finishVector));
  finishUp={finishVector[2],-finishVector[1]}/finishSpan;
  finishAcross=({east,north}-finishCenter)*finishVector/(finishSpan*finishSpan);
  finishAlong=({east,north}-finishCenter)*finishUp+(if racerState[1]>.5 then
    min({hullStations[i]*(axes[1,1:2]*finishUp)-(hullOffset+hullWidths[i])*abs(axes[2,1:2]*finishUp) for i in 1:7}) else 0);
  // A build with only the triangle's three marks has no course to route; the compiler drops this branch.
  if buoyCapacity>3 then
    routeData=routeCoordinates({east,north},points,courseRoute,courseLength,courseLeg,gateCenter,finishCenter);
  else
    routeData=zeros(4,2);
  end if;
  legTarget=routeData[1,:];
  routeApproach=routeData[2,:];
  routeExit=routeData[3,:];
  routePosition=routeData[4,:];
  courseActiveTarget=if (buoyCapacity>3 and courseBuoyCount>.5) then legTarget else
    if stage==2 then {markEast[1],markNorth[1]} else {markEast[2],markNorth[2]};
  lineRight=gateVector/span;
  lineUp={-lineRight[2],lineRight[1]};
  along=({east,north}-gateCenter)*lineUp;
  across=({east,north}-gateCenter)*lineRight/span;
  axes=hullAxes(racerState[2],racerState[3],racerState[4]);
  projectedFore=axes[1,1:2]*lineUp;
  projectedPort=axes[2,1:2]*lineUp;
  frontAlong=along+(if racerState[1]>.5 then
    max({hullStations[i]*projectedFore+(hullOffset+hullWidths[i])*abs(projectedPort) for i in 1:7}) else 0);
  roundingData=roundingCoordinates({east,north},
    if stage==2 then {markEast[1],markNorth[1]} else {markEast[2],markNorth[2]},
    if stage==2 then gateCenter else {markEast[1],markNorth[1]},
    if stage==2 then {markEast[2],markNorth[2]} else gateCenter);
  markApproach=roundingData[1,:];
  markDeparture=roundingData[2,:];
  markPosition=roundingData[3,:];
  pilotTarget=if (buoyCapacity>3 and courseBuoyCount>.5) and stage==2 then
      (if roundingReady then routeExit else routeApproach)
    elseif stage==4 then finishCenter+(if finishReady then -18 else 24)*finishUp
    elseif stage==2 or stage==3 then (if roundingReady then markDeparture else markApproach)
    else gateCenter+lineUp*(if stage==1 and earlyStart<.5 then 14 else -14);
  fleetHeat=if rollingStarts then raceStart+floor((utc-raceStart)/300)*300 else raceStart;
  nextStart=if utc<raceStart then raceStart elseif rollingStarts then fleetHeat+300 else utc;
  countdown=nextStart-utc;
  heatStart=if stage>=2 then started else max(raceStart,fleetHeat);
  when sample(0,scorePeriod) then
    lastSchedule=raceStart;
    scheduleChanged=abs(raceStart-pre(lastSchedule))>1e-6;
    startFraction=-pre(lastFront)/max(1e-8,frontAlong-pre(lastFront));
    finishFraction=pre(lastFinishAlong)/max(1e-8,pre(lastFinishAlong)-finishAlong);
    startedUtc=pre(lastUtc)+min(1,max(0,startFraction))*(utc-pre(lastUtc));
    finishedUtc=pre(lastUtc)+min(1,max(0,finishFraction))*(utc-pre(lastUtc));
    startCross=not initial() and pre(startReady) and pre(lastFront)<=0 and frontAlong>0
      and abs(pre(lastAcross)+startFraction*(across-pre(lastAcross)))<.5
      and startedUtc>=max(fleetHeat,raceStart);
    finishCross=not initial() and pre(lastFinishAlong)>=0 and finishAlong<0
      and abs(pre(lastFinishAcross)+finishFraction*(finishAcross-pre(lastFinishAcross)))<.5;
    legCross=if buoyCapacity<=3 then false else routeCrossing({pre(lastEast),pre(lastNorth)},{east,north},points,
      courseRoute[min(legCapacity,max(1,pre(courseLeg))),:],
      if pre(courseLeg)<=1 then gateCenter else legGeometry(points,courseRoute[max(1,pre(courseLeg)-1),:]),
      if pre(courseLeg)>=courseLength then finishCenter else legGeometry(points,courseRoute[min(legCapacity,pre(courseLeg)+1),:]),zone,(buoyCapacity>3 and courseBuoyCount>.5) and pre(stage)==2);
    courseLeg=if scheduleChanged or pre(stage)<=1 or (pre(stage)==5 and fleetHeat>pre(heat)) then 1
      elseif legCross and pre(courseLeg)<courseLength then pre(courseLeg)+1 else pre(courseLeg);
    heat=fleetHeat;
    stage=if utc<raceStart then 0
          elseif initial() or scheduleChanged then 1
          elseif pre(stage)==0 then (if startCross then 2 else 1)
          elseif fleetHeat>pre(heat) and pre(heat)>=0 and (pre(stage)<=1 or pre(stage)==5) then (if startCross then 2 else 1)
          elseif pre(stage)==1 and startCross then 2
          elseif (buoyCapacity>3 and courseBuoyCount>.5) and legCross and pre(courseLeg)>=courseLength then 4
          elseif not (buoyCapacity>3 and courseBuoyCount>.5) and pre(stage)==2 and passedToPort({pre(lastEast),pre(lastNorth)},{east,north},{markEast[1],markNorth[1]},
            gateCenter,{markEast[2],markNorth[2]},zone) then 3
          elseif not (buoyCapacity>3 and courseBuoyCount>.5) and pre(stage)==3 and passedToPort({pre(lastEast),pre(lastNorth)},{east,north},{markEast[2],markNorth[2]},
            {markEast[1],markNorth[1]},gateCenter,zone) then 4
          elseif pre(stage)==5 and finishAllowed<.5 then 4
          elseif pre(stage)==4 and finishCross and finishAllowed>.5 then 5 else pre(stage);
    startReady=frontAlong<=0;
    earlyStart=if stage<2 and not startReady then 1 else 0;
    // After passing either end, regain room on the course side before
    // steering through the line. A lateral move alone cannot arm a finish.
    finishReady=if stage<>4 or finishAlong<0 then false
      elseif finishAlong>10 then true else pre(finishReady);
    // Keep the departure target through the crossing. A miss outside the
    // scored segment sends the pilot back to the approach side for another try.
    roundingReady=if stage<>pre(stage) or courseLeg<>pre(courseLeg) or (stage<>2 and stage<>3) then false
      elseif (buoyCapacity>3 and courseBuoyCount>.5) then (if routePosition[2]<-5 and routePosition[1]>8 and routePosition[1]<zone-2 then true
        elseif routePosition[2]>1 and (routePosition[1]<.70 or routePosition[1]>zone) then false else pre(roundingReady))
      elseif markPosition[2]<-5 and markPosition[1]>6 and markPosition[1]<zone-2 then true
      elseif markPosition[2]>1 and (markPosition[1]<.70 or markPosition[1]>zone) then false
      else pre(roundingReady);
    started=if stage==2 and pre(stage)<>2 then max(fleetHeat,raceStart) else pre(started);
    finishUtc=if stage<>5 then 0 elseif pre(stage)<>5 then finishedUtc else pre(finishUtc);
    elapsed=if stage==5 then finishUtc-started elseif stage>=2 then utc-started else 0;
    crossed=if scheduleChanged then 0 elseif stage==2 and pre(stage)<>2 then startedUtc else pre(crossed);
    lapTime=if stage==5 then finishUtc-crossed elseif stage>=2 then utc-crossed else 0;
    lastAcross=across;
    lastFront=frontAlong;
    lastFinishAlong=finishAlong;lastFinishAcross=finishAcross;
    lastUtc=utc;
    lastEast=east;
    lastNorth=north;
  end when;
  annotation(Documentation(info="<html>
<p>Supply one row per leg. The first entry selects port rounding (1), starboard rounding
(-1) or a gate (2). The remaining entries identify marks using one-based indices. The
default scoring period is 0.05 s. With rolling starts enabled, another start is
offered every five minutes.</p>
</html>"));
end CourseScoring;
