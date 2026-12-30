// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities;
partial model MarkField "Moored course marks, sight lines and paired contact loads on a racing hull"
  import Rumoca.Marine.Sailing.Shore;
  extends Rumoca.Marine.Sailing.CourseScoring;
  parameter Real markPeriod(unit="s",min=Modelica.Constants.small)=Rumoca.Simulation.Systems.contactTick;
  parameter Integer supportSlots(min=0)=0 "Additional rendered bodies after the marks";
  input Real courseLayout[buoyCapacity+1,2]=zeros(buoyCapacity+1,2)
    "East and north in metres, with the start pin first and the committee boat in the last slot";
  final parameter Real committeeMastTop=Shore.committeeMastTop;
  final parameter Real committeeMastX=Shore.committeeMastX;
  discrete Real stamp(start=0,fixed=true);
  Real fraction;
  output Real markPose[buoyCapacity,3] "Heave, east-axis roll and bow-up pitch for each pyramid";
  Real buoySpeed[buoyCapacity,3],buoyState[buoyCapacity,3],markVelocity[buoyCapacity,2];
  final parameter Real bx[3]=RumPakStd.Entities.Buoy.bx,by[3]=RumPakStd.Entities.Buoy.by;
  final parameter Real pyramidHeight=RumPakStd.Entities.Buoy.height,pyramidDraft=RumPakStd.Entities.Buoy.draft;
  discrete Real buoyWater[buoyCapacity,3](each start=0,each fixed=true),lastBuoyWater[buoyCapacity,3](each start=0,each fixed=true);
  output Real buoyEast[buoyCapacity],buoyNorth[buoyCapacity],activeBuoys;
  parameter Real rigMarkStiffness(unit="N/m")=40000 "Effective compression stiffness of an inflated mark against tensioned wire";
  parameter Real rigMarkDamping(unit="N.s/m")=1400 "Closing-speed damping at the rig contact";
  input Real racerBowRig[4,7]=zeros(4,7) "Hull-frame capsule endpoints and radii for port/starboard bridles and both live forestay segments";
  discrete output Real markWrench[buoyCapacity,12](each start=0,each fixed=true) "Paired contact forces and moments in ENU";
  input Real otherLoads[buoyCapacity,6]=zeros(buoyCapacity,6) "Reactions from additional entrants on the same mark bodies";
  output Real racerLoad[6] "Total ENU contact load on the racer";
  input Real mooringWind[2]=zeros(2),mooringCurrent[2]=zeros(2) "Harbor wind and surface current EN, m/s";
  parameter Real anchorReach[4]={12,12,12,24} "Initial horizontal lead from body center to embedded anchor [m]";
  final parameter Real bowLead=3.06,bowHeight=1.06;
  final parameter Real anchorE[4]=laidE+upE*anchorReach,anchorN[4]=laidN+upN*anchorReach;
  final parameter Real anchorBed[4]={Shore.seabed(anchorE[i],anchorN[i]) for i in 1:4};
  input Real stations[3,3]=[laidE[1:3],laidN[1:3],anchorBed[1:3]]
    "Triangle marks in ENU with seabed height at each anchor";
  input Real localAir[buoyCapacity+1,2]={mooringWind for i in 1:buoyCapacity+1};
  Real lineForce[buoyCapacity+1,3],leadVelocity[buoyCapacity+1,3];
  Rumoca.Simulation.Systems.Render render(nEntities=buoyCapacity+supportSlots)
    "Active marks occupy the first activeBuoys slots";
  RumPakStd.Entities.Buoy marks[buoyCapacity](id={i for i in 1:buoyCapacity},each meshId=2);
  Rumoca.Marine.Environment.MooringLoads markLoads[buoyCapacity](
    each dragArea=fill(RumPakStd.Entities.Buoy.dragArea,2),each center={0,0,(pyramidHeight-pyramidDraft)/3},
    each lead={0,0,-pyramidDraft},each heading=0);
  output Real mooringTension[buoyCapacity+1],anchorPosition[buoyCapacity+1,3],fairlead[buoyCapacity+1,3],rode[buoyCapacity+1];
  Real laid[buoyCapacity+1,2],anchorDistance[buoyCapacity+1];
  input Real externalCourse=0;
  input Real useFleetCourse=0;
  input Real fleetBuoys[buoyCapacity,10]=zeros(buoyCapacity,10)
    "Host buoy east, north, heave, roll, pitch, and their rates";
  input Real fleetCommittee[12]=zeros(12) "Host committee deck pose and twist";
  input Real coursePoints[4,2]=zeros(4,2) "Live body centers from the course simulation";
  input Real courseGateEnds[2,2]=zeros(2,2)
    "Live sighting points from the course simulation, pin then committee";
  Real pinSightArm[3],committeeSightArm[3];
  Boolean hasExternalGate;
  function rodeLoad "Tension-only elastic rode with axial damping"
    input Real lead[3],velocity[3],length,stiffness,damping;
    output Real force[3];
    output Real tension;
  protected Real distance,unit[3];
  algorithm
    distance:=sqrt(lead*lead);
    unit:=lead/max(.001,distance);
    tension:=if distance>length then max(0,stiffness*(distance-length)+damping*(velocity*unit)) else 0;
    force:=-tension*unit;
  end rodeLoad;
  output Real deckState[12] "Origin ENU, yaw/roll/bow-up pitch, linear and angular velocity ENU";
  Real mooringPoint[buoyCapacity+1,3],localBuoyEast[buoyCapacity],localBuoyNorth[buoyCapacity];
  Real activeMark[buoyCapacity];
  Rumoca.Simulation.Core.RenderedPort displayedMarks[buoyCapacity]
    "Presentation poses after applying the selected course and fleet state";
equation
  activeBuoys=if (buoyCapacity>3 and courseBuoyCount>.5) then courseBuoyCount else 3;
  for b in 1:buoyCapacity loop
    activeMark[b]=if noEvent(b<=activeBuoys) then 1 else 0;
    laid[b,:]=if (buoyCapacity>3 and courseBuoyCount>.5) then courseLayout[b,:] else stations[min(b,3),1:2];
  end for;
  laid[buoyCapacity+1,:]=if (buoyCapacity>3 and courseBuoyCount>.5) then courseLayout[buoyCapacity+1,:] else {laidE[4],laidN[4]};
  committeeEast=deckState[1];
  committeeNorth=deckState[2];
  for i in 1:buoyCapacity+1 loop
    anchorDistance[i]=anchorReach[if i==buoyCapacity+1 then 4 else min(i,3)];
    anchorPosition[i,1:2]=laid[i,:]+anchorDistance[i]*{upE,upN};
    anchorPosition[i,3]=if (buoyCapacity>3 and courseBuoyCount>.5) then Shore.seabed(anchorPosition[i,1],anchorPosition[i,2])
      elseif i==buoyCapacity+1 then anchorBed[4] else stations[min(i,3),3];
    rode[i]=sqrt((anchorDistance[i]-(if i==buoyCapacity+1 then bowLead else 0))^2+
      ((if i==buoyCapacity+1 then bowHeight else -pyramidDraft)-anchorPosition[i,3])^2)+
      (if i==buoyCapacity+1 then .45 else .25);
    (lineForce[i,:],mooringTension[i])=rodeLoad(mooringPoint[i,:]-anchorPosition[i,:],
      leadVelocity[i,:],
      rode[i],if i==buoyCapacity+1 then 4200 else 1300,if i==buoyCapacity+1 then 440 else 95);
  end for;
  buoyEast=useFleetCourse*fleetBuoys[:,1]+(1-useFleetCourse)*localBuoyEast;
  buoyNorth=useFleetCourse*fleetBuoys[:,2]+(1-useFleetCourse)*localBuoyNorth;
  markPose=(useFleetCourse*(fleetBuoys[:,3:5])+(1-useFleetCourse)*(buoyState));
  racerLoad={sum(markWrench[:,k]) for k in 1:6};
  when sample(0,markPeriod) then
    markWrench=Rumoca.Marine.Sailing.MarkContact.markContacts(east,north,racerState,hullStations,hullWidths,hullOffset,
      buoyEast,buoyNorth,markPose,
      (useFleetCourse*(fleetBuoys[:,6:7])+(1-useFleetCourse)*(markVelocity)),
      (useFleetCourse*(fleetBuoys[:,8:10])+(1-useFleetCourse)*(buoySpeed)),activeBuoys,racerBowRig,rigMarkStiffness,rigMarkDamping);
  end when;
  for b in 1:buoyCapacity loop
    connect(displayedMarks[b],render.entities[b]);
    displayedMarks[b].id=marks[b].id;
    displayedMarks[b].meshId=marks[b].meshId;
    displayedMarks[b].pose.r={buoyEast[b],buoyNorth[b],markPose[b,1]};
    displayedMarks[b].pose.q=Rumoca.Simulation.Robotics.headingPitchRollToQuat(0,markPose[b,3],markPose[b,2]);
    displayedMarks[b].nLinks=0;
    connect(marks[b].shell,markLoads[b].shell);
    marks[b].origin=laid[b,:];
    marks[b].enabled=activeMark[b];
    marks[b].current=mooringCurrent;
    marks[b].water=(1-fraction)*lastBuoyWater[b,:]+fraction*buoyWater[b,:];
    marks[b].waterRate=(buoyWater[b,:]-lastBuoyWater[b,:])/.1;
    markLoads[b].wind=localAir[b,:];
    markLoads[b].waterLevel=sum(marks[b].water)/3;
    markLoads[b].contact=markWrench[b,7:12]+otherLoads[b,:];
    markLoads[b].tension=lineForce[b,:];
    markVelocity[b,:]=marks[b].velocity;
    buoyState[b,:]=marks[b].pose;
    buoySpeed[b,:]=marks[b].rates;
    mooringPoint[b,:]=markLoads[b].fairlead;
    leadVelocity[b,:]=markLoads[b].velocity;
    fairlead[b,:]=useFleetCourse*({buoyEast[b],buoyNorth[b],markPose[b,1]}+
      transpose(hullAxes(0,markPose[b,2],-markPose[b,3]))*{0,0,-pyramidDraft})+(1-useFleetCourse)*mooringPoint[b,:];
  end for;
  fraction=min(1,max(0,(time-stamp)/.1));
  for b in 1:buoyCapacity loop
    localBuoyEast[b]=if externalCourse>.5 and b<=3 then coursePoints[min(b,3),1] else marks[b].shell.position[1];
    localBuoyNorth[b]=if externalCourse>.5 and b<=3 then coursePoints[min(b,3),2] else marks[b].shell.position[2];
  end for;
  pinEast=buoyEast[1];pinNorth=buoyNorth[1];
  markEast=buoyEast[2:3];markNorth=buoyNorth[2:3];
  // A sighting point moves horizontally as its hull pitches or rolls.
  pinSightArm=transpose(hullAxes(0,markPose[1,2],-markPose[1,3]))*{0,0,pyramidHeight-pyramidDraft};
  committeeSightArm=transpose(hullAxes(deckState[4],deckState[5],-deckState[6]))*{committeeMastX,0,committeeMastTop};
  hasExternalGate=noEvent(externalCourse>.5 and
    (courseGateEnds[2,:]-courseGateEnds[1,:])*(courseGateEnds[2,:]-courseGateEnds[1,:])>.01);
  startGateEnds[1,:]=if hasExternalGate then courseGateEnds[1,:] else
    {pinEast,pinNorth}+(if externalCourse>.5 then zeros(2) else pinSightArm[1:2]);
  startGateEnds[2,:]=if hasExternalGate then courseGateEnds[2,:] else
    {committeeEast,committeeNorth}+(if externalCourse>.5 then zeros(2) else committeeSightArm[1:2]);
  points[1:buoyCapacity,1]=buoyEast;
  points[1:buoyCapacity,2]=buoyNorth;
  points[buoyCapacity+1,:]=deckState[1:2];
end MarkField;
