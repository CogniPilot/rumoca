within Rumoca.Worlds.AucklandTwistedWindTunnel;
model World "Open-jet tunnel operating point and instrumented sail pressure rig"
  parameter Real stepTime(unit="s")=.02;
  input Real speed(unit="m/s")=sqrt(65/1.225),yaw(unit="rad")=19*Modelica.Constants.pi/180;
  input Real fanMode=0,wire[8](each unit="m")=zeros(8);
  discrete Real rpm(start=0,fixed=true),jet(start=0,fixed=true);
  TunnelOperatingPoint drive(previousRpm=rpm,previousJet=jet,elapsed=stepTime,fanMode=fanMode,imposedSpeed=speed);
  PressureRig.Plant rig(jet=if fanMode>.5 then jet else speed,yaw=yaw,wire=wire);
equation
  when sample(stepTime,stepTime) then
    rpm=pre(drive.fanRpm);
    jet=pre(drive.jetSpeed);
  end when;
end World;
