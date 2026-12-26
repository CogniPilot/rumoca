within RumPakStd.Entities.Rdd2;
model System "World-coupled Rdd2"
  extends Rumoca.Simulation.Robotics.AirTerrainSystem(final nSites=1, final linkCount=4);
  Rumoca.Simulation.Core.CommandedSlot command(n=4)
    "Motor commands, normalized 0 to 1, in the plant's motor order";
  Rumoca.Avionics.NavigationEstimateOutput navigation "Ideal state for a connected controller";
  Plant plant(initialXY=spawn.positionENU[1:2],groundAltitude=spawn.positionENU[3],
    initialOrientation=spawn.orientation,windWorld=air[1,:],contactElevation=terrain[1],commands(motor=command.u));
  Real bladeAngle[4](each unit="rad",start={0.25,0.85,-0.43,0.61},each fixed=true) "Blade azimuth about body up at each hub";
equation
  connect(plant.truth,navigation);
  sites[1,:]=plant.truth.positionWorldEnu_m;
  // The truth quaternion is already the Pose convention: scalar first, body FLU to ENU.
  rendered.pose.q=plant.truth.quaternionWorldBody;
  der(bladeAngle)=plant.rotorGeometry.spinDirection.*plant.motorOmega_rad_s;
  for i in 1:linkCount loop
    rendered.linkPose[i,:]=cat(1,
      rendered.pose.r+Rumoca.LieGroups.SO3.Quat.rotate(
        rendered.pose.q,plant.rotorGeometry.positionBodyFlu_m[i,:]),
      Rumoca.LieGroups.SO3.Quat.product(rendered.pose.q,
        {cos(bladeAngle[i]/2),0,0,sin(bladeAngle[i]/2)}));
  end for;
end System;
