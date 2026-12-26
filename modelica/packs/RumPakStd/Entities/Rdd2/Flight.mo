within RumPakStd.Entities.Rdd2;
model Flight "Pilot the RDD2 with the onboard manual trajectory and rate controllers"
  extends Rumoca.Simulation.Robotics.InteractiveScenario(
    redeclare model PlatformType = System,
    system(command(u=controller.motorCommands.motor)));

  parameter Boolean airborneStart=false;
  parameter Boolean waterPresent=false;
  parameter Real waterLevel(unit="m")=0;
  input Real arm(min=0,max=1)=if airborneStart then 1 else 0;
  input Real forward(min=-1,max=1)=0;
  input Real right(min=-1,max=1)=0;
  input Real climb(min=-1,max=1)=0;
  input Real yaw(min=-1,max=1)=0;
  output Real height(unit="m")=system.navigation.positionWorldEnu_m[3]-
    (if waterPresent then max(waterLevel,system.terrain[1]) else system.terrain[1]);
  output Real speed(unit="m/s")=sqrt(sum(system.navigation.velocityWorldEnu_m_s.^2));
  output Real thrust(unit="N")=system.plant.thrustCoefficient_N_s2*sum(system.plant.motorOmega_rad_s.^2);
  output Real stateOfCharge(unit="1",min=0,max=1)=telemetry.stateOfCharge "Remaining fraction of the flight battery";
  discrete output Real impactTime(unit="s",start=-1,fixed=true);
protected
  Telemetry telemetry(position=system.navigation.positionWorldEnu_m-positionENU,
    rotorFraction=system.plant.motorOmega_rad_s/system.plant.omegaMax);
  Boolean armed=arm>0.5;
  Real stick[3]={right,forward,yaw};
  Real collective=0.5*(climb+1);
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
  when waterPresent and system.navigation.positionWorldEnu_m[3]<waterLevel then
    impactTime=time;
  end when;
end Flight;
