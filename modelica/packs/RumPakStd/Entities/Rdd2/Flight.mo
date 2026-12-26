within RumPakStd.Entities.Rdd2;
model Flight "Pilot the RDD2 with the onboard manual trajectory and rate controllers"
  extends PilotSession(
    redeclare model PlatformType = System,
    system(command(u=controller.motorCommands.motor)));

protected
  Telemetry telemetry(position=system.navigation.positionWorldEnu_m-positionENU,
    rotorFraction=system.plant.motorOmega_rad_s/system.plant.omegaMax);
  ManualTrajectorySource reference(engaged=armed,pilot(stick=stick,throttle=collective),
    navigation(positionWorldEnu_m=system.navigation.positionWorldEnu_m,
      velocityWorldEnu_m_s=system.navigation.velocityWorldEnu_m_s,
      quaternionWorldBody=system.navigation.quaternionWorldBody));
  Controller controller(mode=3,armed=armed,pilot(stick=stick,throttle=collective),
    reference(positionWorld_m=reference.positionWorldEnu_m,
      velocityWorld_m_s=reference.velocityWorldEnu_m_s,
      accelerationWorld_m_s2=reference.accelerationWorldEnu_m_s2,
      jerkWorld_m_s3=zeros(3),yaw_rad=reference.yaw_rad,yawRate_rad_s=reference.headingRateCommand_rad_s));
equation
  connect(system.navigation,controller.navigation);
  speed=sqrt(sum(system.navigation.velocityWorldEnu_m_s.^2));
  thrust=system.plant.thrustCoefficient_N_s2*sum(system.plant.motorOmega_rad_s.^2);
  stateOfCharge=telemetry.stateOfCharge;
end Flight;
