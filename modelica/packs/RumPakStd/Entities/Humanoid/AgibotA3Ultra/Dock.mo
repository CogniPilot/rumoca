// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humanoid.AgibotA3Ultra;
partial model Dock "Place an AGIBOT A3 Ultra on a flat dock in an ENU scene"
  parameter Geometry rig "Imported robot geometry";
  parameter Real spawnSurface[3](each unit="m") = {0,0,0}
    "East, north and elevation of the dock at the spawn point";
  input Real effort[rig.joints+6] = zeros(rig.joints+6);
  output Real linkPose[rig.bodies,7] = robot.rendered.linkPose;
  output Real position[rig.joints+7] = robot.position;
  output Real velocity[rig.joints+6] = robot.velocity;

  function dockTerrain "Constant dock elevation passed as field data"
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := data[1];
  end dockTerrain;

  inner Rumoca.Simulation.Robotics.EarthWorld world(
    final nData=1, data={spawnSurface[3]}, redeclare function terrain = dockTerrain);

protected
  model DockedRobot
    extends System;
  end DockedRobot;

  DockedRobot robot(
    rig=rig, effort=effort,
    initialPosition=cat(1,spawnSurface+rig.initialPosition[1:3],rig.initialPosition[4:rig.joints+7]));
end Dock;
