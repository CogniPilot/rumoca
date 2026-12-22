within RumPakStd.Entities.Powerboat.SeaRaySundancer320;
model Plant "Sea Ray Sundancer 320 with twin steerable sterndrives"
  extends Rumoca.Marine.Powerboats.PartialPlaningCruiser(referenceMass=6890,
    hullStations={-3.74,-2.77,-1.54,-.15,1.34,3.12,5.48},stripHalfBeam={.61,.75,.80,.80,.71,.57,.012},
    stripOffset=.65,addedHeaveMass=4800,rollInertia=11500,pitchInertia=65000,yawInertia=34000,
    quadraticDragDisplacement=192,quadraticDragPlaning=24.3,linearDragDisplacement=240,
    fuelCapacity=598,fuelCenter={-1.42,0,-.27},idleFuelRate=6,fullFuelRate=182);
  Rumoca.Marine.Propulsion.TwinSterndrive propulsion(
    rpm=if starterRemaining>1e-8 then 0 else shaftRPM,helm=helmLever,surge=surge,density=waterDensity,
    upInBody=rotationBodyToENU[3,:],depth=fill(meanSeaLevel,2)+driveWaterElevation-drivePointsENU[:,3]);
equation
  for i in 1:2 loop
    drivePointsENU[i,:]={east,north,up}+rotationBodyToENU*propulsion.centres[i,:];
  end for;
  driveForce=heelPitch*propulsion.force;
  driveMoment=heelPitch*propulsion.moment;
  propellerWetFraction=propulsion.wetFraction;
  engine={shaftRPM,sqrt(surge^2+sway^2),propulsion.thrust,propulsion.steering};
end Plant;
