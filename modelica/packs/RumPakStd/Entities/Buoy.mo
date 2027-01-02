within RumPakStd.Entities;
model Buoy "Ballasted inflatable triangular race mark with three flotation cells"
  extends Rumoca.Simulation.Robotics.Body;
  constant Real bx[3]={0,.55,-.55},by[3]={.6351,-.31755,-.31755};
  constant Real radius=1.34,height=1.75,draft=.10;
  constant Real area=3*sqrt(3.0)*radius^2/4;
  constant Real mass=1025*area*height/3*(1-(1-draft/height)^3);
  constant Real dragArea=.95*sqrt(3.0)*radius*(height-draft)^2/(2*height);
  parameter Real ballastDepth(unit="m")=.20;
  parameter Real rollDamping(unit="N.m.s")=50;
  input Real enabled,origin[2],current[2],water[3],waterRate[3];
  Rumoca.Simulation.Robotics.ShellPort shell;
  output Real offset[2](each start=0,each fixed=true),velocity[2](each start=0,each fixed=true);
  output Real pose[3](each start=0,each fixed=true) "Heave, roll and bow-up pitch";
  output Real rates[3](each start=0,each fixed=true);
protected
  Real depth[3],lift[3],stationRate[3],flowVelocity[2];
equation
  rendered.pose.r={origin[1]+offset[1],origin[2]+offset[2],pose[1]};
  rendered.pose.q=Rumoca.Simulation.Robotics.headingPitchRollToQuat(0,pose[3],pose[2]);
  rendered.nLinks=0;
  shell.position=rendered.pose.r;
  shell.rotation=Rumoca.LieGroups.SO3.EulerB321.to_DCM({0,-pose[3],pose[2]});
  shell.velocity={velocity[1],velocity[2],rates[1]};
  shell.spin={cos(pose[3])*rates[2],-rates[3],sin(pose[3])*rates[2]};
  flowVelocity=current-velocity;
  der(offset)=enabled*velocity;
  (1.5*mass)*der(velocity)=enabled*(shell.wrench[1:2]+(22+138*sqrt(flowVelocity*flowVelocity))*flowVelocity);
  der(pose)=enabled*rates;
  for j in 1:3 loop
    depth[j]=max(0,min(height,draft+water[j]-pose[1]-by[j]*sin(pose[2])-bx[j]*sin(pose[3])));
    stationRate[j]=rates[1]+by[j]*cos(pose[2])*rates[2]+bx[j]*cos(pose[3])*rates[3];
    lift[j]=if depth[j]>0 then max(0,1025*9.80665*area*height/9*
      (1-(1-depth[j]/height)^3)+120*(waterRate[j]-stationRate[j])) else 0;
  end for;
  mass*der(rates[1])=enabled*(sum(lift)-mass*9.80665+shell.wrench[3]);
  (.40*mass)*der(rates[2])=enabled*(cos(pose[3])*shell.wrench[4]+sin(pose[3])*shell.wrench[6]
    +cos(pose[2])*(by*lift)-mass*9.80665*ballastDepth*sin(pose[2])-rollDamping*rates[2]);
  (.40*mass)*der(rates[3])=enabled*(-shell.wrench[5]+cos(pose[3])*(bx*lift)
    -mass*9.80665*ballastDepth*sin(pose[3])-rollDamping*rates[3]);
  annotation(Documentation(info="<html>
<p>Supply two horizontal current components and three water heights and rates, one per
flotation station. The pose vector orders heave, roll and bow-up pitch. The default ballast
depth is 0.20 m. Setting enabled to zero freezes the motion derivatives.</p>
</html>"));
end Buoy;
