within RumPakStd.Systems;
partial model PowerboatHelm "Drive a planing boat with a single throttle and a port-positive helm"
  extends Rumoca.Simulation.Robotics.InteractiveScenario(
    system(plant(throttleLever=throttleLever,helmLever=helmLever)));
  input Real throttleLever(min=-1,max=1)=0 "Astern to ahead";
  input Real helmLever(min=-1,max=1)=0 "Starboard to port";
  output Real speed(unit="m/s")=system.plant.engine[2] "Through-water surge speed";
  output Real rpm=system.plant.engine[1];
  output Real fuel(unit="l")=system.plant.fuelState[1];
end PowerboatHelm;
