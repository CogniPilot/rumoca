// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
model ClubSkipper "An independent scorecard, right-of-way calls and helm orders"
  import Sailing=Rumoca.Marine.Sailing;
  import H=RumPakStd.Entities.Hobie16;
  extends Rumoca.Marine.Sailing.CourseScoring(final buoyCapacity=3,final rollingStarts=false,
    hullStations=H.keelStations,hullWidths=H.hullWidths,hullOffset=H.hullOffset,
    utc=time,finishAllowed=turns.allowed);
  parameter Real callPeriod(unit="s",min=Modelica.Constants.small)=Rumoca.Simulation.Systems.contactTick;
  input Real ends[2,2],marks[3,2],committee[2],wind[2],logSpeed;
  input Real neighbors[3,9],loads[3],touch[3];
  Sailing.RacePenalties turns(final callPeriod=callPeriod,nPeers=3,startSignal=raceStart,traffic=neighbors,position={east,north},heading=racerState[2],
    speed=logSpeed,upwind=upwind,stage=stage,countdown=countdown,marks=marks,markLoad=touch,peerLoad=loads);
  Rumoca.Simulation.Core.CommandedPort orders(n=2);
protected
  Real upwind=atan2(-wind[2],-wind[1]);
  Real traffic[6,9]=cat(1,neighbors,{{1,marks[i,1],marks[i,2],0,0,0,0,0,4} for i in 1:3});
  Real target[2]=if turns.owed>0 then Sailing.SailingTactics.penaltyEscape(
    {east,north},racerState[2],upwind,neighbors,marks) else pilotTarget;
  // Ease the sheets on short approaches. The same angular response covers
  // more water at full speed and can carry the hull past the gate.
  Real remaining[2]=target-{east,north};
  Real approach=min(1,sqrt(remaining*remaining)/38);
  discrete Real helm(start=0,fixed=true);
equation
  startGateEnds=ends;
  pinEast=marks[1,1];
  pinNorth=marks[1,2];
  markEast=marks[2:3,1];
  markNorth=marks[2:3,2];
  committeeEast=committee[1];
  committeeNorth=committee[2];
  points[1:3,:]=marks;
  points[4,:]=committee;
  when sample(0,.2) then
    helm=if racerState[1]<.5 then racerState[2]
      elseif turns.owed>0 and turns.clear then racerState[2]+.8
      else Rumoca.Marine.Harbor.Tactics.harborCourse({east,north},racerState[2],logSpeed,
        target,upwind,sqrt(wind*wind),.96,pre(helm),traffic);
  end when;
  orders.u={helm,if stage==5 then .36 elseif turns.owed>0 then .72 else .48+.52*approach};
end ClubSkipper;
