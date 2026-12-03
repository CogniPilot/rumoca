within Rumoca.Worlds.AucklandTwistedWindTunnel;
model World "Open-jet tunnel operating point and instrumented sail pressure rig"
  extends Rumoca.Simulation.PartialEnvironment;
  parameter Real stepTime(unit="s")=.02;
  input Real speed(unit="m/s")=sqrt(65/1.225),yaw(unit="rad")=19*Modelica.Constants.pi/180;
  input Real fanMode=0,wire[8](each unit="m")=zeros(8);
  discrete Real rpm(start=0,fixed=true),jet(start=0,fixed=true);
  TunnelOperatingPoint drive(previousRpm=rpm,previousJet=jet,elapsed=stepTime,fanMode=fanMode,imposedSpeed=speed);
  PressureRig.Plant rig(jet=if fanMode>.5 then jet else speed,yaw=yaw,wire=wire);
equation
  for i in 1:nSites loop
    terrain[i]=0;
    surface[i]=terrain[i];
    water[i,:]=zeros(3);
    air[i,:]=if abs(sites[i,2])<=3.5 and sites[i,3]>=0 and sites[i,3]<=3.5 then
      rig.jet*TwistWires.direction(sites[i,3],wire) else zeros(3);
  end for;
  when sample(stepTime,stepTime) then
    rpm=pre(drive.fanRpm);
    jet=pre(drive.jetSpeed);
  end when;
end World;
