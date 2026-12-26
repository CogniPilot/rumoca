within Rumoca.Simulation.Robotics;
partial model SampledBody "Rigid entity with the first field sample at its origin"
  extends PartialSystem;
  extends Body(rendered(final maxLinks=0));
equation
  rendered.pose.r=sites[1,:];
  rendered.nLinks=0;
  annotation(Documentation(info="<html><p>Supply the first site in ENU metres and the scalar-first FLU-to-ENU quaternion in rendered.pose.q. Additional sites can sample the environment independently. Articulated bodies and off-centre probes can use PartialSystem directly.</p></html>"));
end SampledBody;
