within RumPakStd.Entities.Rdd2;
model System "World-coupled Rdd2"
  extends AirVehicle(hubs=plant.rotorGeometry.positionBodyFlu_m,
    bladeAngle(start=Airframe.parkedAngles, each fixed=true));
  Rumoca.Simulation.Core.CommandedSlot command(n=4)
    "Motor commands, normalized 0 to 1, in the plant's motor order";
  Rumoca.Avionics.NavigationEstimateOutput navigation "Ideal state for a connected controller";
  output Real rotorFraction[4]=plant.motorOmega_rad_s/plant.omegaMax;
  output Real thrust(unit="N")=plant.thrustCoefficient_N_s2*sum(plant.motorOmega_rad_s.^2);
protected
  Real acceleration[6], normalLoad[Airframe.probeCount], rollingSpeed[Airframe.probeCount];
  Plant plant(final standalonePlane=false,contactWrenchBody=inertia*(acceleration-plant.freeAcceleration),
    initialXY=spawn.positionENU[1:2],groundAltitude=spawn.positionENU[3],
    initialOrientation=spawn.orientation,windWorld=air[1,:],commands(motor=command.u));
equation
  connect(plant.truth,navigation);
  velocity = navigation.velocityWorldEnu_m_s;
  angularVelocity = rotation*plant.truth.angularVelocityBodyFlu_rad_s;
  (acceleration,normalLoad,rollingSpeed)=Rumoca.Simulation.Systems.CoupledSurfaceContacts.solve(
    surface.witnesses,rotation,inertia,
    cat(1,plant.truth.angularVelocityBodyFlu_rad_s,transpose(rotation)*plant.truth.velocityWorldEnu_m_s),
    plant.freeAcceleration,zeros(Airframe.probeCount,3),fill(0.6,Airframe.probeCount,2),
    Airframe.skidReference,Airframe.skidImpedance,FlightControl.ratePeriod,0,true,surface.supportVelocity);
  sites[1,:]=plant.truth.positionWorldEnu_m;
  // The continuous attitude can drift from unit length between solver steps.
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.normalize(plant.truth.quaternionWorldBody);
  der(bladeAngle)=plant.rotorGeometry.spinDirection.*plant.motorOmega_rad_s;
end System;
