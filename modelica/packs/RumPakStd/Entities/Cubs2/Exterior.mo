within RumPakStd.Entities.Cubs2;
partial model Exterior "Articulated Sport Cub with named control surfaces and rolling gear"
  import Quat=Rumoca.LieGroups.SO3.Quat;
  extends Rumoca.Simulation.Robotics.AirTerrainSystem(final linkCount=8);
  output Real propellerAngle(unit="rad",start=0,fixed=true) "Unwrapped visual shaft angle";
protected
  Real angles[linkCount](each unit="rad");
  Real wheelTravel[3](each unit="m",each start=0,each fixed=true);
  Real rollSpeed[3](each unit="m/s"),propellerSpeed(unit="rad/s");
  Real ailAngle(unit="rad"),elevAngle(unit="rad"),rudAngle(unit="rad");
equation
  der(propellerAngle)=propellerSpeed;
  der(wheelTravel)=rollSpeed;
  // Positive roll raises the right trailing edge. A positive elevator
  // angle raises both sides of the tail in the body's forward-left-up frame.
  angles=cat(1,{-ailAngle,ailAngle,elevAngle,rudAngle,propellerAngle},
    {wheelTravel[i]/Rig.tyreRadius[i] for i in 1:3});
  for i in 1:linkCount loop
    rendered.linkPose[i,:]=cat(1,
      rendered.pose.r+Quat.rotate(rendered.pose.q,Rig.pivots[i,:]),
      Quat.product(if i==8 then Quat.product(rendered.pose.q,
        {cos(rudAngle/2),0,0,sin(rudAngle/2)}) else rendered.pose.q,
        cat(1,{cos(angles[i]/2)},Rig.axes[i,:]*sin(angles[i]/2)/sqrt(sum(Rig.axes[i,:].^2)))));
  end for;
end Exterior;
