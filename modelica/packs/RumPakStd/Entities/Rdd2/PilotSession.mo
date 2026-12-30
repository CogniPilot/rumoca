within RumPakStd.Entities.Rdd2;

// SPDX-License-Identifier: Apache-2.0

partial model PilotSession "Pilot commands, instruments and water contact for a placed RDD2"
  extends Rumoca.Simulation.Robotics.InteractiveScenario(
    redeclare replaceable model PlatformType = System constrainedby AirVehicle);

  parameter Boolean airborneStart=false;
  parameter Boolean waterPresent=false;
  parameter Real waterLevel(unit="m")=0;
  input Real arm(min=0,max=1)=if airborneStart then 1 else 0;
  input Real forward(min=-1,max=1)=0;
  input Real right(min=-1,max=1)=0;
  input Real climb(min=-1,max=1)=0;
  input Real yaw(min=-1,max=1)=0;
  output Real height(unit="m")=system.sites[1,3]-
    (if waterPresent then max(waterLevel,system.supportHeight) else system.supportHeight);
  output Real speed(unit="m/s");
  output Real thrust(unit="N");
  output Real stateOfCharge(unit="1",min=0,max=1);
  output Real batteryVoltage(unit="V") "Terminal voltage under the current motor load";
  output Real baseStationRssi "Estimated power received at the launch point in dBm";
  discrete output Real impactTime(unit="s",start=-1,fixed=true);
protected
  Boolean armed=arm>0.5;
  Real stick[3]={right,forward,yaw};
  Real collective=0.5*(climb+1);
equation
  when waterPresent and system.sites[1,3]<waterLevel then
    impactTime=time;
  end when;
end PilotSession;
