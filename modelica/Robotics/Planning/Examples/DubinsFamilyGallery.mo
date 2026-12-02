within Robotics.Planning.Examples;
model DubinsFamilyGallery "All six feasible families for a common boundary condition"
  Robotics.Planning.Examples.DubinsFamilySample lsl(
    pathType=Robotics.Planning.Dubins.PathType.LSL);
  Robotics.Planning.Examples.DubinsFamilySample rsr(
    pathType=Robotics.Planning.Dubins.PathType.RSR);
  Robotics.Planning.Examples.DubinsFamilySample lsr(
    pathType=Robotics.Planning.Dubins.PathType.LSR);
  Robotics.Planning.Examples.DubinsFamilySample rsl(
    pathType=Robotics.Planning.Dubins.PathType.RSL);
  Robotics.Planning.Examples.DubinsFamilySample rlr(
    pathType=Robotics.Planning.Dubins.PathType.RLR);
  Robotics.Planning.Examples.DubinsFamilySample lrl(
    pathType=Robotics.Planning.Dubins.PathType.LRL);
  annotation(experiment(StartTime=0.0, StopTime=1.0, Interval=0.0025));
end DubinsFamilyGallery;
