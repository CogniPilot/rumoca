within RumPakStd.Entities.BostonWhaler190;
model System "World-coupled BostonWhaler190"
  extends Rumoca.Marine.Powerboats.PoweredHull(
    final nSites=6,headingENU=plant.boatPose[6],
    wakeStations=plant.hullStations,wakeBeam=plant.halfStripBeam,wakeOffset=.50,
    roller=plant.bowRollerBody,stemHeight=.20,
    anchor(sternX=-2.91,halfBeam=1.215,gunwale=-.21,mass=7,holdingForce=1800,breakoutForce=800,rodeBrakeLoad=3000),
    windage(dragArea={2.1,5.2},center={-.42,0,.56}),
    final contactMass=plant.mass,
    contacts(final sites=plant.contactSites,final meshes={plant.hull},final faces=plant.hullFaces,
      frame(position=plant.boatPose[1:3],rotation=plant.rotationBodyToENU,
        velocity=plant.velocityENU,spin=plant.angularVelocityENU)));
  output Real sections[4,2,3],waterline[2,2,3],loads[4,2,3],strength[4];
protected
  Real centre[4,3];
  Plant plant(throttleLever=throttleLever,helmLever=helmLever,bilgePump=bilgePump,
    initialEast=spawn.positionENU[1],initialNorth=spawn.positionENU[2],
    initialHeading=spawn.yawENU,initialZ=spawn.positionENU[3]+.2,
    waterVelocityENU=water[1,:],stationSeaElevation=surface[2:5],propellerSeaElevation=surface[6],
    externalWrench=hullWrench);
equation
  wakeAttitude=plant.boatPose[4:5];
  // Distribute the actual aft and forward cell volumes over the corresponding
  // waterplane strips. This conserves displacement on each side during heel.
  for h in 1:2 loop
    for j in 1:3 loop
      wakeVolume[h,j]=plant.cellVolume[h+2]*plant.stripArea[j]/sum(plant.stripArea[1:3]);
      wakeVolume[h,j+3]=plant.cellVolume[h]*plant.stripArea[j+3]/sum(plant.stripArea[4:6]);
    end for;
    for j in 1:2 loop
      waterline[h,j,:]=transpose(plant.rotationBodyToENU)*
        ({sites[1+h+2*(j-1),1],sites[1+h+2*(j-1),2],surface[1+h+2*(j-1)]}-plant.boatPose[1:3]);
    end for;
  end for;
  speed=plant.engine[2];
  rpm=plant.engine[1];
  engineRunning=plant.engineRunning;
  starterRemaining=plant.starterRemaining;
  fuel=plant.fuelState[1];
  burn=plant.fuelState[3];
  wheelAngle=plant.engine[4];
  propellerWet=plant.propellerWetFraction;
  bilge=plant.bilgeState[1];
  drain=plant.bilgeState[3];
  sites[1,:]=plant.boatPose[1:3];
  for k in 1:4 loop
    sites[k+1,:]={plant.stationSamplePointsENU[k,1],plant.stationSamplePointsENU[k,2],plant.boatPose[3]};
    centre[k,:]=transpose(plant.rotationBodyToENU)*(plant.buoyancyLoads[k,1:3]-plant.boatPose[1:3]);
    sections[k,1,:]=centre[k,:]-{0,.60,0};
    sections[k,2,:]=centre[k,:]+{0,.60,0};
    (loads[k,:,:],strength[k])=Rumoca.GUI.inspectionArrow(centre[k,:],
      transpose(plant.rotationBodyToENU)*plant.buoyancyLoads[k,4:6],1000);
  end for;
  sites[6,:]=plant.propellerPositionENU;
end System;
