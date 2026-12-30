within RumPakStd.Entities.Rdd2;
model Flight "Pilot the RDD2 with the onboard manual trajectory and rate controllers"
  extends PilotSession(
    redeclare model PlatformType = PilotVehicle,
    system(command(u=controller.motorCommands.motor)));

protected
  model PilotVehicle "Expose the same local air sample used by the continuous plant"
    extends System;
    output Real windENU[3](each unit="m/s")=air[1,:];
  end PilotVehicle;

  Telemetry telemetry(position=system.navigation.positionWorldEnu_m-positionENU,
    rotorFraction=system.rotorFraction);
  ManualTrajectorySource reference(engaged=armed,stickDeadband=0,stickExpo=0,
    pilot(stick=stick,throttle=collective),
    navigation(positionWorldEnu_m=system.navigation.positionWorldEnu_m,
      velocityWorldEnu_m_s=system.navigation.velocityWorldEnu_m_s,
      quaternionWorldBody=system.navigation.quaternionWorldBody));
  Controller controller(mode=3,armed=armed,pilot(stick=stick,throttle=collective),
    reference(positionWorld_m=reference.positionWorldEnu_m,
      velocityWorld_m_s=reference.velocityWorldEnu_m_s,
      accelerationWorld_m_s2=reference.accelerationWorldEnu_m_s2-FlightControl.dragAcceleration(
        system.velocity, system.windENU, system.navigation.quaternionWorldBody),
      jerkWorld_m_s3=zeros(3),yaw_rad=reference.yaw_rad,yawRate_rad_s=reference.headingRateCommand_rad_s));
equation
  connect(system.navigation,controller.navigation);
  thrust=system.thrust;
  stateOfCharge=telemetry.stateOfCharge;
  batteryCurrent=telemetry.current;
  batteryVoltage=telemetry.batteryVoltage;
  baseStationRssi=telemetry.baseStationRssi;
end Flight;
