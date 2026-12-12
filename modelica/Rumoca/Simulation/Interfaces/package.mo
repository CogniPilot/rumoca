within Rumoca.Simulation;
package Interfaces "Temporary aliases to Core and Robotics while each owner moves their files; removed before the PR"
  extends Modelica.Icons.InterfacesPackage;
  record Pose = Core.Pose;
  partial connector PartialComponent = Core.PartialComponent;
  connector RenderedPort = Core.RenderedPort;
  connector RenderedSlot = Core.RenderedSlot;
  connector CommandedPort = Core.CommandedPort;
  connector CommandedSlot = Core.CommandedSlot;
  connector SensedPort = Robotics.SensedPort;
  connector SensedSlot = Robotics.SensedSlot;
  connector CollidablePort = Robotics.CollidablePort;
  connector CollidableSlot = Robotics.CollidableSlot;
  function headingPitchRollToQuat = Robotics.headingPitchRollToQuat;
  partial model Entity = Robotics.Body;
  partial model MountedEntity = Robotics.MountedEntity;
end Interfaces;
