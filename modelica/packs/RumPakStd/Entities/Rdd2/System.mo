within RumPakStd.Entities.Rdd2;
model System "World-coupled Rdd2"
  extends AirVehicle(hubs=plant.rotorGeometry.positionBodyFlu_m,
    bladeAngle(start=Airframe.parkedAngles, each fixed=true));
  Rumoca.Simulation.Core.CommandedSlot command(n=4)
    "Motor commands, normalized 0 to 1, in the plant's motor order";
  Rumoca.Avionics.NavigationEstimateOutput navigation "Ideal state for a connected controller";
  Plant plant(initialXY=spawn.positionENU[1:2],groundAltitude=spawn.positionENU[3],
    initialOrientation=spawn.orientation,windWorld=air[1,:],contactElevation=supportHeight,commands(motor=command.u));
equation
  connect(plant.truth,navigation);
  sites[1,:]=plant.truth.positionWorldEnu_m;
  // The truth quaternion is already the Pose convention: scalar first, body FLU to ENU.
  rendered.pose.q=plant.truth.quaternionWorldBody;
  der(bladeAngle)=plant.rotorGeometry.spinDirection.*plant.motorOmega_rad_s;
end System;
