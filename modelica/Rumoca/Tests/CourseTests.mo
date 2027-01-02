// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
package CourseTests "Scoring against fixed points independent of hull dynamics"
  model Triangle
    extends Marine.Sailing.CourseScoring(final buoyCapacity=3,utc=time,racerState=zeros(11),
      hullStations=zeros(7),hullWidths=zeros(7),hullOffset=0);
  equation
    points=[-10,0;0,20;-20,10;10,0];
    pinEast=points[1,1];
    pinNorth=points[1,2];
    committeeEast=points[4,1];
    committeeNorth=points[4,2];
    markEast=points[2:3,1];
    markNorth=points[2:3,2];
    startGateEnds={points[1,:],points[4,:]};
  end Triangle;

  model Suite "Port roundings, early starts and interpolated lap times"
    Real boat[2]=if time<.025 then {0,-1} elseif time<.075 then {0,1}
      elseif time<.125 then {4,22} elseif time<.175 then {0,24}
      elseif time<.225 then {-24,12} elseif time<.275 then {-24,8}
      elseif time<.325 then {0,1} else {0,-1};
    Triangle lap(east=boat[1],north=boat[2]);
    Triangle finalResults(rollingStarts=false,east=boat[1],north=boat[2],
      raceStart=if time<.385 then 0 else .39);
    Triangle outside(east=11,north=boat[2]);
    Triangle recall(raceStart=.10,east=0,north=if time<.125 then 1 else if time<.175 then -1 else 1);
  equation
    when time>=.12 then
      assert(lap.stage==2 and outside.stage==1, "Only a crossing between the ends counts");
      assert(recall.stage==1 and recall.earlyStart>.5, "Early starter should return behind the line");
    end when;
    when time>=.17 then
      assert(lap.stage==3, "First rounding failed");
    end when;
    when time>=.27 then
      assert(lap.stage==4 and recall.stage==2, "Second rounding or return and restart failed");
    end when;
    when time>=.37 then
      assert(lap.stage==5 and abs(lap.elapsed-.325)<1e-6 and abs(lap.lapTime-.30)<1e-6,
        "Finish must interpolate both crossings and keep lap and race clocks separate");
    end when;
    when time>=.47 then
      assert(finalResults.stage==1 and finalResults.elapsed<=0 and finalResults.lapTime<=0,
        "A new start releases the previous result even within the first second");
    end when;
    annotation(experiment(StopTime=.50,Interval=.005));
  end Suite;
  model Penalties "Separate repeated bumps from new contact and count only turns sailed clear"
    Real x=if time<.15 then 2 else 14+2*time;
    Real yaw=mod(time*2*Modelica.Constants.pi,2*Modelica.Constants.pi);
    Real load=if (time>.008 and time<.019) or (time>.027 and time<.039) then 3 else 0;
    Marine.Sailing.RacePenalties hull(nMarks=1,nPeers=1,marks=[0,0],position={x,0},
      heading=-1.57,speed=2,stage=2,countdown=0,upwind=0,markLoad={0},peerLoad={5*load},
      traffic=[1,2,1,1.57,0,0,0,0,1],startSignal=if time<.5 then 0 else .5);
    Marine.Sailing.RacePenalties hit(nMarks=1,nPeers=1,marks=[0,0],position={x,0},
      heading=yaw,speed=2,stage=2,countdown=0,upwind=0,markLoad={load});
    Marine.Sailing.RacePenalties tack(nMarks=1,marks=[0,0],position={x,0},
      heading=yaw,speed=if time>.4 and time<.46 then 0 else 2,stage=2,countdown=0,upwind=0,markLoad={load});
    Marine.Sailing.RacePenalties stopped(nMarks=1,marks=[0,0],position={x,0},
      heading=yaw,speed=0,stage=2,countdown=0,upwind=0,markLoad={load});
    Marine.Sailing.RacePenalties waiting(nMarks=1,marks=[0,0],position={x,0},
      heading=yaw,speed=2,stage=0,countdown=280,upwind=0,markLoad={load});
  equation
    when time>.07 then
      assert(abs(hull.owed-2)<.01,"One bouncing hull contact counts as one give-way incident");
      assert(abs(hit.owed-1)<.01 and hit.degrees<.01 and waiting.owed<.01,"Contact eligibility or release failed");
    end when;
    when time>.70 then
      assert(hull.owed<.01 and hull.degrees<.01,"Penalties belong to one race");
      assert(tack.degrees>hit.degrees-24 and tack.degrees<hit.degrees-18,"Stalled tack lost its arc or counted stationary rotation");
      assert(hit.allowed<.5 and hit.degrees>100 and hit.degrees<240,"A partial turn cannot clear the finish");
    end when;
    when time>1.24 then
      assert(tack.allowed>.5 and hit.allowed>.5 and hit.degrees<.01 and abs(stopped.owed-1)<.01,"Only a turn under way counts");
    end when;
    annotation(experiment(StopTime=1.3,Interval=.01));
  end Penalties;
  annotation(Documentation(info="<html>
<p>The triangle course isolates scoring from boat motion. Inspect the assertions in
<a href=\"modelica://Rumoca.Tests.CourseTests.Suite\">Suite</a> to see how an early start,
repeated contact and a crossing between samples affect a lap.</p>
</html>"));
end CourseTests;
