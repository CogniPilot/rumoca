// SPDX-License-Identifier: Apache-2.0
within Rumoca.Marine.Powerboats;
partial model PoweredHull "A sampled rigid hull with a bow roller, a windage centre and a contact shell"
  extends Rumoca.Simulation.Robotics.WaterSystem(body=contacts.body);
  parameter Real roller[3](each unit="m") "Roller in forward, port, up axes";
  parameter Real stemHeight(unit="m")=0 "Height of hull origin at initialization";
  parameter Real contactMass(unit="kg",min=1) "Loaded mass used for obstacle response";
  parameter Real wakeStations[7],wakeBeam[7],wakeOffset "Longitudinal stations, half widths and transverse strip offset [m]";
  input Real lowerAnchor(min=0,max=1)=0;
  input Real headingENU(unit="rad");
  input Real throttleLever(min=-1,max=1)=0,helmLever(min=-1,max=1)=0,bilgePump(min=0,max=1)=0;
  output Real speed(unit="m/s"),rpm,fuel(unit="l"),burn,wheelAngle(unit="rad"),propellerWet;
  output Real apparent(unit="m/s")=flowSpeed[1];
  output Real flowArrows[2,2,3],flowSpeed[2] "Apparent wind and sampled water velocity in hull axes";
  output Real wakeHeading(unit="rad")=headingENU;
  output Real wakeForward(unit="m/s"),wakeLateral(unit="m/s");
  discrete output Real bowSources[14,6](each start=0,each fixed=true);
  output Real engineRunning,starterRemaining(unit="s");
  output Real bilge "Water in the bilge [l]";
  output Real drain "Pump flow [l/s]";
  output Real lineOut(unit="m")=anchor.paid;
  output Real tension(unit="N")=anchor.tension;
  output Real embedment=anchor.embedment;
  output Real depth(unit="m")=max(0,surface[1]-sounding.height[1]);
protected
  constant Real contactRate(unit="rad/s")=20 "Nominal angular frequency of the compliant dock reaction";
  Rumoca.Simulation.Systems.ShellContacts contacts(
    final meshStiffness=contactMass*contactRate^2,
    bodyId=bodyId,final nObstacles=nObstacles+nBodies,boxes=cat(1,obstacles,bodies[:,1:7]));
  Rumoca.Marine.Environment.HullWindage windage(
    wind=airVelocity[1:2],velocity=contacts.frame.velocity,omega=contacts.frame.spin,
    attitude=contacts.frame.rotation,heading=headingENU,waterLevel=surface[1]-sites[1,3]);
  Rumoca.Simulation.Systems.Collision.TerrainQuery sounding(
    nSites=2,sites={anchor.bowMount,anchor.position});
  Rumoca.Marine.Mooring.FairleadAnchor anchor(
    bowX=roller[1],stowed=spawn.positionENU+{0,0,stemHeight}+Rumoca.LieGroups.SO3.Quat.rotate(spawn.orientation,roller),
    lower=lowerAnchor,sea=surface[1],current=water[1,1:2],
    mountSeabed=sounding.height[1],anchorSeabed=sounding.height[2],
    bowMount=sites[1,:]+arm,bowVelocity=contacts.frame.velocity+cross(contacts.frame.spin,arm),
    boatRotation=contacts.frame.rotation,angularVelocity=contacts.frame.spin);
  Real wakeVolume[2,6] "Displacement at the port and starboard strips [m3]";
  Real wakeAttitude[2] "Hull heel and pitch [rad]";
  Real throughWater[2]=contacts.frame.velocity[1:2]-water[1,1:2];
  Real hullWrench[6] "Force and moment about the origin, ENU";
  Real airVelocity[3]=world.air(sites[1,:],time,world.data);
  Real arm[3]=contacts.frame.rotation*roller;
  Real cable[3]=if noEvent(anchor.paid>.22 or lowerAnchor>.5) then anchor.reaction else zeros(3);
equation
  (flowArrows[1,:,:],flowSpeed[1])=Rumoca.GUI.inspectionArrow(windage.center,
    transpose(contacts.frame.rotation)*(airVelocity-contacts.frame.velocity),1.5);
  (flowArrows[2,:,:],flowSpeed[2])=Rumoca.GUI.inspectionArrow(zeros(3),
    transpose(contacts.frame.rotation)*water[1,:],.35);
  wakeForward={cos(headingENU),sin(headingENU)}*throughWater;
  wakeLateral={-sin(headingENU),cos(headingENU)}*throughWater;
  when sample(0,.1) then
    bowSources=Rumoca.Marine.Environment.BowWavePatch.hullSources({wakeForward,wakeLateral},
      Rumoca.Marine.Environment.hullSource(0,0,0,wakeAttitude[1],wakeAttitude[2],wakeStations,wakeOffset,wakeVolume),
      wakeStations,wakeBeam,separatedStern=true,
      sharedTransomDraft=sum(wakeVolume[:,1])/((wakeStations[2]-wakeStations[1])*(wakeBeam[1]+wakeBeam[2])));
  end when;
  hullWrench=contacts.frame.wrench+windage.wrench+
    cat(1,cable,cross(anchor.guide[2,:]-sites[1,:],cable));
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.from_DCM(contacts.frame.rotation);
end PoweredHull;
