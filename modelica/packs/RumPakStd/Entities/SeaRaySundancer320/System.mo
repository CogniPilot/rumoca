within RumPakStd.Entities.SeaRaySundancer320;
model System "World-coupled SeaRaySundancer320"
  extends Rumoca.Marine.Powerboats.PoweredHull(
    final nSites=15,headingENU=plant.boatPose[6],
    wakeStations=plant.hullStations,wakeBeam=plant.stripHalfBeam,wakeOffset=plant.stripOffset,
    roller={5.51,0,1.38},anchor(sternX=-4.53,halfBeam=1.615,gunwale=-.53),
    windage(dragArea={4.8,12.6},center={.32,0,.94}),
    final contactMass=plant.referenceMass,
    contacts(final sites=plant.contactSites,
      final meshes={plant.cruiserShellVertices},final faces=plant.cruiserShellFaces,
      frame(position=plant.boatPose[1:3],rotation=plant.rotationBodyToENU,
        velocity=plant.velocityENU,spin=plant.angularVelocityENU)));
  input Real driveMode(min=0,max=2)=0,autoTabs(min=0,max=1)=1;
  input Real portTab(min=0,max=12)=0,starboardTab(min=0,max=12)=0;
  output Real portRPM=plant.propulsion.shaftSpeeds[1];
  output Real starboardRPM=plant.propulsion.shaftSpeeds[2];
  output Real portAngle=plant.controls.tabAngle[1];
  output Real starboardAngle=plant.controls.tabAngle[2];
  output Real twist=plant.controls.twist;
  output Real sections[12,3,3],waterline[2,6,3],loads[12,2,3],strength[12];
protected
  Plant plant(throttleLever=throttleLever,helmLever=helmLever,bilgePump=bilgePump,
    driveMode=driveMode,autoTabs=autoTabs,tabCommand={portTab,starboardTab},
    initialEast=spawn.positionENU[1],initialNorth=spawn.positionENU[2],
    initialHeading=spawn.yawENU,
    externalWrench=hullWrench,meanSeaLevel=surface[1],waterVelocityENU=water[1,:],
    sectionWaterElevation={{surface[1+(h-1)*6+j]-surface[1] for j in 1:6} for h in 1:2},
    driveWaterElevation=surface[14:15]-fill(surface[1],2));
equation
  wakeVolume=plant.sectionVolume;
  wakeAttitude=plant.boatPose[4:5];
  speed=plant.engine[2];
  rpm=plant.engine[1];
  engineRunning=plant.engineRunning;
  starterRemaining=plant.starterRemaining;
  fuel=plant.fuelState[1];
  burn=plant.fuelState[3];
  wheelAngle=plant.engine[4];
  propellerWet=plant.propellerWetFraction;
  bilge=1000*plant.bilge.volume;
  drain=1000*plant.bilge.pumpFlow;
  sites[1,:]=plant.boatPose[1:3];
  for h in 1:2 loop
    for j in 1:6 loop
      sites[1+(h-1)*6+j,:]=plant.sectionPointsENU[h,j,:];
      sections[(h-1)*6+j,2,:]=transpose(plant.rotationBodyToENU)*(plant.sectionPointsENU[h,j,:]-plant.boatPose[1:3]);
      sections[(h-1)*6+j,1,:]=sections[(h-1)*6+j,2,:]-{0,.5*(wakeBeam[j]+wakeBeam[j+1]),0};
      sections[(h-1)*6+j,3,:]=sections[(h-1)*6+j,2,:]+{0,.5*(wakeBeam[j]+wakeBeam[j+1]),0};
      waterline[h,j,:]=sections[(h-1)*6+j,2,:]+plant.rotationBodyToENU[3,:]*
        (surface[1+(h-1)*6+j]-plant.sectionPointsENU[h,j,3]);
      (loads[(h-1)*6+j,:,:],strength[(h-1)*6+j])=Rumoca.GUI.inspectionArrow(
        sections[(h-1)*6+j,2,:],plant.rotationBodyToENU[3,:]*plant.sectionLift[h,j],1000);
    end for;
  end for;
  sites[14:15,:]=plant.drivePointsENU;
end System;
