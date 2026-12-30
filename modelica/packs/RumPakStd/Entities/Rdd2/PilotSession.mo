within RumPakStd.Entities.Rdd2;

// SPDX-License-Identifier: Apache-2.0

partial model PilotSession "Pilot commands, instruments and impacts for a placed RDD2"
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
    (if waterPresent then max(freeSurface,system.supportHeight) else system.supportHeight);
  output Real speed(unit="m/s")=sqrt(sum(system.velocity.^2)) "Magnitude of the ENU velocity, including climb";
  output Real thrust(unit="N");
  output Real stateOfCharge(unit="1",min=0,max=1);
  output Real batteryCurrent(unit="A") "Estimated current from all motors and avionics";
  output Real batteryVoltage(unit="V") "Terminal voltage under the current motor load";
  output Real baseStationRssi "Estimated power received at the launch point in dBm";
  discrete output Real impactTime(unit="s",start=-1,fixed=true);
protected
  Real freeSurface(unit="m")=waterLevel "Water at the current position, uniform by default";
  Real waterGap(unit="m")=if freeSurface>system.supportHeight then
    noEvent(min(system.probeBottom[:,3]))-freeSurface else Modelica.Constants.inf;
  Boolean armed=arm>0.5;
  Real stick[3]={right,forward,yaw};
  Real collective=0.5*(climb+1);
equation
  when system.hardImpact or (waterPresent and waterGap<=0) then
    impactTime=time;
  end when;
end PilotSession;
