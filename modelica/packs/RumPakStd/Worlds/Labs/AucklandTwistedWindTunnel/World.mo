within RumPakStd.Worlds.Labs.AucklandTwistedWindTunnel;
model World "Open-jet tunnel operating point and instrumented sail pressure rig"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    nData=10,
    redeclare function air = jetAir,
    redeclare function terrain = floor,
    redeclare function surface = floor);
  function jetAir "The open jet inside the test section, its twist set by the wires; still air outside"
    extends Rumoca.Simulation.Core.Fields.VectorField;
  algorithm
    v := if abs(r[2])<=3.5 and r[3]>=0 and r[3]<=3.5 then data[1]*TwistWires.direction(r[3],data[2:9]) else zeros(3);
  end jetAir;
  function floor "The tunnel floor"
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := data[10];
  end floor;
  parameter Real stepTime(unit="s")=.02;
  input Real speed(unit="m/s")=sqrt(65/1.225),yaw(unit="rad")=19*Modelica.Constants.pi/180;
  input Real fanMode=0,wire[8](each unit="m")=zeros(8);
  discrete Real rpm(start=0,fixed=true),jet(start=0,fixed=true);
  TunnelOperatingPoint drive(previousRpm=rpm,previousJet=jet,elapsed=stepTime,fanMode=fanMode,imposedSpeed=speed);
  PressureRig.Plant rig(jet=if fanMode>.5 then jet else speed,yaw=yaw,wire=wire);
equation
  data=cat(1,{rig.jet},wire,{0}) "Jet speed, wire settings, floor height";
  when sample(stepTime,stepTime) then
    rpm=pre(drive.fanRpm);
    jet=pre(drive.jetSpeed);
  end when;
end World;
