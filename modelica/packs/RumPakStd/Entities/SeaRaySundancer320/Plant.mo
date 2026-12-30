within RumPakStd.Entities.SeaRaySundancer320;
model Plant "Sea Ray Sundancer 320 with twin steerable sterndrives"
  extends Hull;
  input Real driveMode(min=0,max=2)=0,autoTabs(min=0,max=1)=1,tabCommand[2]=zeros(2);
  input Real bilgePump(min=0,max=1)=0;
  parameter Real initialBilgeLitres(min=0,max=1344)=0;
  extends Rumoca.Marine.Powerboats.PartialPlaningCruiser(referenceMass=6890,
    hullStations={-3.74,-2.77,-1.54,-.15,1.34,3.12,5.48},stripHalfBeam={.61,.75,.80,.80,.71,.57,.012},
    stripOffset=.65,addedHeaveMass=4800,rollInertia=11500,pitchInertia=65000,yawInertia=34000,
    quadraticDragDisplacement=192,quadraticDragPlaning=24.3,linearDragDisplacement=240,
    powerplant(throttleLever=controls.demand),
    payloadMass=waterDensity*bilge.volume,payloadCenter={-1.56,0,.38+.5*bilge.standingDepth},
    fuelCapacity=598,fuelCenter={-1.42,0,-.27},idleFuelRate=6,fullFuelRate=182);
  Rumoca.Marine.Powerboats.CruiserManeuvering controls(
    aheadLimit=shaftRpmAhead,asternLimit=shaftRpmAstern,shaftPower=propulsion.shaftPower,
    shaftTimeConstant=shaftTimeConstant,throttle=throttleLever,helm=helmLever,mode=driveMode,
    automatic=autoTabs,manual=tabCommand,surge=surge,sway=sway,yawRate=yawRate,
    roll=roll,pitch=pitch,depth=tabDepth,mass=mass,enabled=powerplant.engineRunning);
  Rumoca.Marine.Powerboats.OpenCockpitBilge bilge(
    cockpitArea=3.2,rimHeight=.42,initialVolume=initialBilgeLitres*.001,
    crestWidth={.48,.48,.95,.95},rimDepth=rimDepth,scupperDepth=scupperDepth,
    pumpCommand=bilgePump,upright=rotationBodyToENU[3,3]);
  Rumoca.Marine.Propulsion.TwinSterndrive propulsion(shaftPower=261000,
    rpm=if starterRemaining>1e-8 then 0 else .5*sum(controls.shafts),
    differentialRPM=if starterRemaining>1e-8 then 0 else .5*(controls.shafts[1]-controls.shafts[2]),
    helm=controls.steer,toe=controls.toe,surge=surge,density=waterDensity,
    upInBody=rotationBodyToENU[3,:],depth=fill(meanSeaLevel,2)+driveWaterElevation-drivePointsENU[:,3]);
protected
  Real tabDepth[2],scupperDepth[2],rimDepth[4];
equation
  for i in 1:2 loop
    tabDepth[i]=meanSeaLevel+sectionWaterElevation[i,1]-up
      -rotationBodyToENU[3,:]*{controls.tabX,(3-2*i)*controls.tabY,controls.tabZ};
    rimDepth[i]=meanSeaLevel+sectionWaterElevation[i,1]-up
      -rotationBodyToENU[3,:]*{-3.255,(3-2*i)*1.14,.80};
    rimDepth[i+2]=meanSeaLevel+sectionWaterElevation[i,3]-up
      -rotationBodyToENU[3,:]*{-.845,(3-2*i)*1.60,.94};
    scupperDepth[i]=meanSeaLevel+sectionWaterElevation[i,1]-up
      -rotationBodyToENU[3,:]*{-3.255,(3-2*i)*1.14,.38};
    drivePointsENU[i,:]={east,north,up}+rotationBodyToENU*propulsion.centres[i,:];
  end for;
  lateralForce=controls.sideForce;
  driveForce=heelPitch*propulsion.force+controls.tabForce;
  driveMoment=heelPitch*propulsion.moment+controls.tabMoment+{0,0,controls.sideX*lateralForce};
  propellerWetFraction=propulsion.wetFraction;
  engine={.5*(abs(propulsion.shaftSpeeds[1])+abs(propulsion.shaftSpeeds[2])),sqrt(surge^2+sway^2),propulsion.thrust,propulsion.steering};
end Plant;
