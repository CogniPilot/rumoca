within Rumoca.Marine.Powerboats;
model InboardPlaningCruiser "Reduced-order inboard cruiser with a shaft propeller and planar V-hull strips"
  extends PartialPlaningCruiser;
  Marine.Propulsion.CruiserPropulsion propulsion(waterDensity=waterDensity,shaftRevolutions=shaftRPM/60,
    helm=helmLever,upInBody=rotationBodyToENU[3,:],
    propellerInflow=waterRelativeBody+cross(transpose(rotationBodyToENU)*angularVelocityENU,propulsion.propellerCenter),
    rudderInflow=waterRelativeBody+cross(transpose(rotationBodyToENU)*angularVelocityENU,propulsion.rudderCenter),
    propellerDepth=meanSeaLevel+driveWaterElevation[1]-drivePointsENU[1,3],
    rudderDepth=meanSeaLevel+driveWaterElevation[2]-drivePointsENU[2,3]);
protected
  Real shaftRPM(start=0,fixed=true),effectiveThrottle;
equation
  effectiveThrottle=powerplant.engineRunning*powerplant.throttle;
  der(shaftRPM)=((if effectiveThrottle>=0 then shaftRpmAhead else shaftRpmAstern)*effectiveThrottle-shaftRPM)/shaftTimeConstant;
  lateralForce=-mass*(1.5+.45*abs(sway))*sway;
  drivePointsENU[1,:]={east,north,up}+rotationBodyToENU*propulsion.propellerCenter;
  drivePointsENU[2,:]={east,north,up}+rotationBodyToENU*propulsion.rudderCenter;
  driveForce=heelPitch*(propulsion.propellerForce+propulsion.rudderForce);
  driveMoment=heelPitch*(cross(propulsion.propellerCenter,propulsion.propellerForce)+
    cross(propulsion.rudderCenter,propulsion.rudderForce)+propulsion.shaftReaction);
  engine={shaftRPM,surge,propulsion.propellerThrust,propulsion.rudderAngle};
  propellerWetFraction=propulsion.propellerWetFraction;
  annotation(Documentation(info="<html><p>A reduced-order 7.6 m inboard cruiser. A fixed-angle shaft and immersed rudder use the open-water propulsion model. Two rows of six V-section strips provide heave and restoring moments. An empirical axial resistance changes between the displacement and planing regimes.</p><p>The world supplies water elevations and any contact, mooring or other external wrench. Hull coordinates are forward, port and up. The six-component pose follows the Ocean SeaRayCruise Scenario's convention, with pitch positive bow-down.</p></html>"));
end InboardPlaningCruiser;
