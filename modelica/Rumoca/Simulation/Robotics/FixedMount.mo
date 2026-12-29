within Rumoca.Simulation.Robotics;
partial model FixedMount "Place a mounted entity at an ENU station without a vehicle"
  extends PartialSystem(final nSites=1);
  replaceable model Device = MountedEntity constrainedby MountedEntity;
  parameter Integer id(min=1)=1;
  parameter Integer meshId(min=0)=0;
  extends FixedPose(positionENU=spawn.positionENU,heading=spawn.heading);
  Core.RenderedPort rendered;
protected
  Device device(final id=id,final meshId=meshId);
equation
  device.mount.id=0;
  device.mount.meshId=0;
  device.mount.pose.r=positionENU;
  device.mount.pose.q=orientation;
  device.mount.nLinks=0;
  connect(device.rendered,rendered);
  sites[1,:]=device.rendered.pose.r;
end FixedMount;
