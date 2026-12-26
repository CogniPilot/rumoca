within Rumoca.Simulation.Robotics;
partial model SampledBody "Entity with its first field sample at the body origin"
  extends PartialSystem;
  parameter Integer linkCount(min=0)=0 "Rendered parts with their own poses";
  extends Body(rendered(final maxLinks=linkCount));
equation
  rendered.pose.r=sites[1,:];
  rendered.nLinks=linkCount;
  annotation(Documentation(info="<html><p>Supply the first site in ENU metres and the scalar-first FLU-to-ENU quaternion in rendered.pose.q. Supply a world-space linkPose for each moving part. Additional sites sample the environment independently. Use PartialSystem for an off-centre first probe.</p></html>"));
end SampledBody;
