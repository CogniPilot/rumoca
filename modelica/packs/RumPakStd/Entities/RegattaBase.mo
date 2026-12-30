within RumPakStd.Entities;
partial model RegattaBase "The full course with a moving committee launch, mounted flag and incident wave grids"
  import Rumoca.Marine.Sailing.Shore;
  import Rumoca.Marine.Sailing.CommitteeFlag;
  extends MarkField(final supportSlots=2);
  Real localDeck[12];
  Rumoca.Simulation.Core.RenderedPort displayedLaunch;
  replaceable Real wakeTile[64,64];
  replaceable Real backgroundTile[32,32];
  input Real driftEast,driftNorth,tide,swellHeight;
  input Real windSea[12,4]=zeros(12,4) "Wind-frame wavevectors, amplitudes and phases of the short incident waves";
  input Real windSeaBearing=windBearing;
  replaceable Real hullWaveTile[64,64];
  input Real bowSources[14,6]=zeros(14,6),bowFrame[4]=zeros(4),bowSpeed[2]=zeros(2);
  input Real seaClockOffset=0 "Seconds added to local time for incident sea phase";
  parameter Real swellBearing=Rumoca.Marine.Environment.SpectralSea.swellBearing;
  input Real swellK=Rumoca.Marine.Environment.SpectralSea.swellK;
  input Real swellOmega=sqrt(Modelica.Constants.g_n*Rumoca.Marine.Environment.SpectralSea.swellK*
    tanh(Rumoca.Marine.Environment.SpectralSea.swellK*Rumoca.Marine.Environment.SpectralSea.nearshoreDepth));
  final parameter Real committeeContactVertices[42,3]=Shore.committeeVertices();
  final parameter Integer committeeContactFaces[80,3]=Shore.committeeFaces();
  final parameter Real committeeFittingVertices[Shore.committeeFittingCount,8,3]=Shore.committeeFittings();
  final parameter Integer fittingContactFaces[12,3]=Shore.boxFaces();
  final parameter Real committeePadGeometry[5]=cat(1,Shore.committeePadCenter,2*Shore.landingPadHalf);
  final parameter Real committeeBoardGeometry[5]=Shore.committeeBoard;
  output Real launchPose[3] "Elevation, roll and bow-up pitch of anchored launch [m,rad,rad]";
  Real stationE[4],stationN[4];
  Real water[4];
  RumPakStd.Entities.BostonWhaler190.Moored launch(id=buoyCapacity+1,meshId=3,
    heading=windBearing+Modelica.Constants.pi,origin=laid[buoyCapacity+1,:],water=water,current=mooringCurrent);
  CommitteeFlag flag(id=buoyCapacity+2,offset={committeeMastX,0,3.60},wind=localAir[buoyCapacity+1,:],deck=deckState);
  Rumoca.Marine.Environment.MooringLoads launchLoads(dragArea={2.1,5.2},center={-.42,0,.56},
    lead={bowLead,0,bowHeight},heading=launch.attitude[2],wind=localAir[buoyCapacity+1,:],
    waterLevel=sum(water)/4,
    contact=landingReaction,tension=lineForce[buoyCapacity+1,:]);
  input Real landingReaction[6] "Drone contact wrench on launch, world ENU";
  function elevationAt = Rumoca.Marine.Environment.elevationAt;
  function stationChop "Short-wave pressure head averaged over a buoyancy station"
    input Real modes[12,4],bearing,e,n,amplitude,k,direction,phase;
    output Real height;
  protected
    Real along,across,lee,exposure;
  algorithm
    along:=e*cos(bearing)+n*sin(bearing);
    across:=n*cos(bearing)-e*sin(bearing);
    lee:=max(0,min(1,(-amplitude*k*cos(phase)*cos(direction-bearing)-.015)/.135));
    exposure:=1-.62*lee*lee*(3-2*lee);
    height:=0;
    for i in 1:12 loop
      // A half-metre Gaussian footprint attenuates sub-station wavelengths.
      height:=height+modes[i,3]*exp(-.125*(modes[i,1]^2+modes[i,2]^2))*
        cos(modes[i,1]*along+modes[i,2]*across+modes[i,4]);
    end for;
    height:=height*exposure;
  end stationChop;
equation
  launchPose={deckState[3],deckState[5],deckState[6]};
  connect(launch.rendered,flag.mount);
  connect(displayedLaunch,render.entities[buoyCapacity+1]);
  connect(flag.rendered,render.entities[buoyCapacity+2]);
  connect(launch.shell,launchLoads.shell);
  localDeck=cat(1,if externalCourse>.5 then coursePoints[4,:] else launch.shell.position[1:2],
    launch.attitude,launch.shell.velocity,launch.shell.spin);
  deckState=useFleetCourse*fleetCommittee+(1-useFleetCourse)*localDeck;
  displayedLaunch.id=launch.id;
  displayedLaunch.meshId=launch.meshId;
  displayedLaunch.pose.r=deckState[1:3];
  displayedLaunch.pose.q=Rumoca.Simulation.Robotics.headingPitchRollToQuat(deckState[4],deckState[6],deckState[5]);
  displayedLaunch.nLinks=0;
  mooringPoint[buoyCapacity+1,:]=launchLoads.fairlead;
  leadVelocity[buoyCapacity+1,:]=launchLoads.velocity;
  fairlead[buoyCapacity+1,:]=(useFleetCourse*(fleetCommittee[1:3]+
    transpose(hullAxes(fleetCommittee[4],fleetCommittee[5],-fleetCommittee[6]))*{bowLead,0,bowHeight})+(1-useFleetCourse)*(mooringPoint[buoyCapacity+1,:]));
  for k in 1:4 loop
    stationE[k]=laid[buoyCapacity+1,1]+launch.stationOffsets[k,1];
    stationN[k]=laid[buoyCapacity+1,2]+launch.stationOffsets[k,2];
    // The Whaler plant owns the 10 Hz station sampler.
    water[k]=tide+elevationAt(backgroundTile,stationE[k],stationN[k],64)
        +stationChop(windSea,windSeaBearing,stationE[k],stationN[k],swellHeight,swellK,swellBearing,
          swellK*(stationE[k]*cos(swellBearing)+stationN[k]*sin(swellBearing))-swellOmega*(time+seaClockOffset))
        +Rumoca.Marine.Environment.localWaveElevation(wakeTile,hullWaveTile,{stationE[k],stationN[k]},{driftEast,driftNorth},{east,north},64)
        +Rumoca.Marine.Environment.nearHullElevation(bowSources,bowFrame,bowSpeed,{stationE[k],stationN[k]})
        +swellHeight*sin(swellK*(stationE[k]*cos(swellBearing)+stationN[k]*sin(swellBearing))-swellOmega*(time+seaClockOffset));
  end for;
  when sample(0,.1) then
    for b in 1:buoyCapacity loop
      for j in 1:3 loop
        buoyWater[b,j]=if b>activeBuoys then 0 else tide+elevationAt(backgroundTile,localBuoyEast[b]+bx[j],localBuoyNorth[b]+by[j],64)
          +stationChop(windSea,windSeaBearing,localBuoyEast[b]+bx[j],localBuoyNorth[b]+by[j],swellHeight,swellK,swellBearing,
            swellK*((localBuoyEast[b]+bx[j])*cos(swellBearing)+(localBuoyNorth[b]+by[j])*sin(swellBearing))-swellOmega*(time+seaClockOffset))
          +Rumoca.Marine.Environment.localWaveElevation(wakeTile,hullWaveTile,{localBuoyEast[b]+bx[j],localBuoyNorth[b]+by[j]},{driftEast,driftNorth},{east,north},64)
          +Rumoca.Marine.Environment.nearHullElevation(bowSources,bowFrame,bowSpeed,{localBuoyEast[b]+bx[j],localBuoyNorth[b]+by[j]})
          +swellHeight*sin(swellK*((localBuoyEast[b]+bx[j])*cos(swellBearing)+(localBuoyNorth[b]+by[j])*sin(swellBearing))-swellOmega*(time+seaClockOffset));
      end for;
    end for;
    lastBuoyWater=if initial() then buoyWater else pre(buoyWater);
    stamp=time;
  end when;
end RegattaBase;
