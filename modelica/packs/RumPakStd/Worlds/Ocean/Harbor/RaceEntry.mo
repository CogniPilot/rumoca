// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
partial model RaceEntry "Race timing and observations shared by both club fleets"
  parameter Real raceTick(unit="s",min=Modelica.Constants.small)=Rumoca.Simulation.Systems.contactTick;
  final parameter Real scorePeriod=max(.05,raceTick);
  parameter Real ownKind;
  input Real fleetSize(min=0,max=2)=0 "Additional club racers";
  Real hullHits[2];
  ClubFleet fleet(final raceTick=raceTick,count=fleetSize,
    own={1,race.east,race.north,race.racerState[2],race.racerState[6],race.racerState[7],
      race.racerState[8],race.racerState[5],ownKind},
    ownTilt=race.racerState[3:4],committee=committee,ends=race.startGateEnds,marks=marks,
    level=race.markPose,drift=race.markVelocity,rates=race.buoySpeed,start=signalTime,
    wireStiffness=race.rigMarkStiffness,wireDamping=race.rigMarkDamping);
  output Real amberStage=fleet.status[1],blueStage=fleet.status[2];
  output Real amberTime=fleet.lap[1],blueTime=fleet.lap[2];
  input Real laySignal=0,layTarget=0,layEast=0,layNorth=0;
  input Real startSignal=0 "Increment to call a new start";
  input Real startSequence=1 "Select an immediate, one-minute or five-minute start";
  CourseEditor editor(final editPeriod=scorePeriod,original=[race.laidE[1:3],race.laidN[1:3],race.anchorBed[1:3]],
    reach=race.anchorReach[1:3],upwind={race.upE,race.upN},committee=committeeStation[1:2],
    vessel={race.east,race.north},request=laySignal,target=layTarget,east=layEast,north=layNorth,stage=race.stage);
  output Real layoutStatus=editor.status;
  ClubCourse race(final markPeriod=raceTick,final scorePeriod=scorePeriod,
    utc=time,otherLoads=fleet.reaction,stations=editor.stations,raceStart=signalTime,finishAllowed=turns.allowed);
  Rumoca.Marine.Sailing.RacePenalties turns(final callPeriod=raceTick,
    nPeers=3,startSignal=signalTime,traffic=neighbors,peerLoad={hullHits[1],hullHits[2],0},position={race.east,race.north},heading=race.racerState[2],
    speed=sqrt(race.racerState[6]^2+race.racerState[7]^2),upwind=race.windBearing+Modelica.Constants.pi,
    stage=race.stage,countdown=race.countdown,marks=marks,
    markLoad={sqrt(race.markWrench[i,1:3]*race.markWrench[i,1:3]) for i in 1:3});
  output Real penaltyTurns=turns.owed;
  output Real turnProgress=turns.degrees;
  output Real raceStage=race.stage;
  output Real raceCountdown=if race.stage<1 then race.countdown else 0;
  output Real raceElapsed=race.elapsed;
  output Real raceLap=race.lapTime;
  output Real raceRecall=race.earlyStart;
  output Real raceDistance=sqrt(delta*delta);
  output Real raceBearing=mod(atan2(delta[1],delta[2])*180/Modelica.Constants.pi,360);
  discrete output Real bestLap(start=0,fixed=true);
protected
  Real marks[3,2]=[race.buoyEast,race.buoyNorth];
  Real committee[1,9]=[1,race.committeeEast,race.committeeNorth,race.deckState[4],0,0,0,0,3];
  Real neighbors[3,9]=cat(1,fleet.vessels,committee);
  Real navigation[8,9]=cat(1,{{1,marks[i,1],marks[i,2],0,0,0,0,0,4} for i in 1:3},committee,zeros(4,9));
  Real headingToTurn=if turns.owed>0 and turns.clear then 1 else 0;
  Real pilotGoal[2]=if turns.owed>0 then Rumoca.Marine.Sailing.SailingTactics.penaltyEscape(
    {race.east,race.north},race.racerState[2],turns.upwind,neighbors,marks) else race.pilotTarget;
  Real delta[2]=race.pilotTarget-{race.east,race.north};
  discrete Real signalTime(start=0,fixed=true);
  discrete Real request(start=0,fixed=true);
equation
  when sample(0,scorePeriod) then
    request=startSignal;
    signalTime=if initial() then 0 elseif request>pre(request) then
      time+(if startSequence<.5 then 0 elseif startSequence<1.5 then 60 else 300)
      else pre(signalTime);
    bestLap=if race.stage==5 and race.lapTime>0 and (pre(bestLap)<=0 or race.lapTime<pre(bestLap))
      then race.lapTime else pre(bestLap);
  end when;
end RaceEntry;
