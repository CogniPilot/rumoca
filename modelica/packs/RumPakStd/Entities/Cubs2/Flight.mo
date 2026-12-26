within RumPakStd.Entities.Cubs2;
model Flight "Fly the Sport Cub with normalized pilot commands"
  extends Rumoca.Simulation.Robotics.InteractiveScenario(
    redeclare model PlatformType = System,
    system(aileron=roll,elevator=pitch,rudder=yaw,throttle=throttle));

  input Real roll(min=-1,max=1)=0 "Positive banks right";
  input Real pitch(min=-1,max=1)=0 "Positive pitches up";
  input Real yaw(min=-1,max=1)=0 "Positive turns left";
  input Real throttle(min=0,max=1)=0;
  output Real airspeed(unit="m/s")=system.plant.airspeed;
  output Real height(unit="m")=system.plant.position[3]-system.terrain[1];
end Flight;
