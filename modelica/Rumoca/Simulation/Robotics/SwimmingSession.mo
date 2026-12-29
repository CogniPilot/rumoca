// SPDX-License-Identifier: Apache-2.0
within Rumoca.Simulation.Robotics;
partial model SwimmingSession "Body-relative swimming commands and measurements in the local water field"
  extends SwimmingCommands;
  extends InteractiveScenario(system(patrol=patrol,turn=turn,pitch=pitch,effort=effort,bank=bank,sprint=sprint));
  output Real depth(unit="m")=max(0,system.surface[1]-system.sites[1,3]);
  output Real speed(unit="m/s")=sqrt(system.swimmingVelocity*system.swimmingVelocity);
  output Real climbRate(unit="m/s")=system.swimmingVelocity[3];
  output Real power(unit="W")=system.musclePower;
  output Real heightAboveTerrain(unit="m")=system.sites[1,3]-floorProbe.height[1];
protected
  Rumoca.Simulation.Systems.Collision.TerrainQuery floorProbe(
    nSites=1,sites=system.sites[1:1,:]);
end SwimmingSession;
