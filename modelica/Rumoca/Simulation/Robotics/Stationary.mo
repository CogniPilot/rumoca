within Rumoca.Simulation.Robotics;
model Stationary "Fixed pose for a scene object without a running system"
  extends SampledBody(final nSites=1);
  extends FixedPose(positionENU=spawn.positionENU,heading=spawn.heading);
equation
  sites[1,:]=positionENU;
  rendered.pose.q=orientation;
end Stationary;
