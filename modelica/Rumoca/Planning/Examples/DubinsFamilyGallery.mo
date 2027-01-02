within Rumoca.Planning.Examples;
model DubinsFamilyGallery "All six feasible families for a common boundary condition"
  Planning.Examples.DubinsFamilySample lsl(
    pathType=Planning.Dubins.PathType.LSL);
  Planning.Examples.DubinsFamilySample rsr(
    pathType=Planning.Dubins.PathType.RSR);
  Planning.Examples.DubinsFamilySample lsr(
    pathType=Planning.Dubins.PathType.LSR);
  Planning.Examples.DubinsFamilySample rsl(
    pathType=Planning.Dubins.PathType.RSL);
  Planning.Examples.DubinsFamilySample rlr(
    pathType=Planning.Dubins.PathType.RLR);
  Planning.Examples.DubinsFamilySample lrl(
    pathType=Planning.Dubins.PathType.LRL);
  annotation(experiment(StartTime=0.0, StopTime=1.0, Interval=0.0025),
    Documentation(info="<html>
<p>Plot y against x for the six instances. L and R denote left and right arcs and S denotes a
straight segment. All six share endpoint conditions, so the plot isolates the effect of
changing segment order.</p>
</html>"));
end DubinsFamilyGallery;
