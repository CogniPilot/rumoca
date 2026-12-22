within RumPakStd.Entities.GroundVehicle.Defender110.Test;
model ScenarioDrive "The driver commands reach the vehicle through a world scenario"
  extends Rumoca.Simulation.Robotics.Scenario(
    redeclare model PlatformType = RumPakStd.Entities.GroundVehicle.Defender110.System(drive=pedal,steering=wheel));
  Real pedal=if time<3 then 1 else 0 "Accelerator command";
  Real wheel=if time>=1 and time<3 then -1 else 0 "Steering command";
equation
  when time>=2.99 then
    assert(system.plant.state[4]>10,"The scenario's accelerator command drives the vehicle");
    assert(system.plant.attitude[1]<-.3 and system.plant.chassisENU[1]<-1,
      "The scenario's left steering command turns the vehicle counterclockwise, toward the west");
    assert(system.terrain[1]==0 and min(system.plant.wheelNormal)>0,"The world's level ground carries all four wheels");
  end when;
  annotation(experiment(StopTime=3.5));
end ScenarioDrive;
