// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.AgibotA3Ultra;
partial model Plant "A3 Ultra geometry and aerodynamic parameters"
  extends Rumoca.Simulation.Robotics.FloatingPlant(
    redeclare record RigData = Geometry,
    dragArea={.68,.42,.19},pressureCenter={0,0,.24});
end Plant;
