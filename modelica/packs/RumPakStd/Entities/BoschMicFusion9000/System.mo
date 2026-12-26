within RumPakStd.Entities.BoschMicFusion9000;
model System "Stationary Bosch MIC IP fusion 9000i"
  extends Rumoca.Simulation.Robotics.FixedMount(redeclare model Device = Mounted);
  input Real panRate(unit="rad/s")=0;
  input Real tiltRate(unit="rad/s")=0;
  input Real zoom(min=1,max=30)=1;
equation
  device.command.u={panRate,tiltRate,zoom};
end System;
