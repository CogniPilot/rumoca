within Rumoca.Simulation.Systems;
model SectionContacts "Sample a moving link with elliptical cross sections against the shared scene"
  parameter Real profile[:,4] "Station, height of centre, half beam and half height";
  parameter Real damping;
  parameter Boolean spanwise=false;
  extends ShellContacts(final sites=Collision.sectionSites(profile,damping,spanwise));
  input Real origin[3],speed[3] "Link origin and velocity in ENU";
  input Real angles[3],rates[3] "Heading, nose-up pitch and starboard-down roll, and their rates";
  output Real orientation[4]=Robotics.headingPitchRollToQuat(angles[1],angles[2],angles[3]);
  output Real force[3]=frame.wrench[1:3],moment[3]=frame.wrench[4:6];
  Real forward[3]={cos(angles[1]),sin(angles[1]),0};
  Real port[3]={-forward[2],forward[1],0};
equation
  frame.position=origin;
  frame.velocity=speed;
  frame.rotation=Rumoca.LieGroups.SO3.Quat.to_DCM(orientation);
  frame.spin={0,0,rates[1]}-port*rates[2]+frame.rotation[:,1]*rates[3];
  annotation(Documentation(info="<html>
<h4>Using a cross-section profile</h4>
<p>Each row of <code>profile</code> specifies a station along the link, the height of the section centre, the half beam and the half height. The system samples an ellipse at each station to generate contact sites for <a href=\"modelica://Rumoca.Simulation.Systems.ShellContacts\">ShellContacts</a>.</p>
<p>Supply the moving link’s origin, velocity, angles and angular rates. The <code>force</code> and <code>moment</code> outputs give the combined contact load for the link.</p>
</html>"));
end SectionContacts;
