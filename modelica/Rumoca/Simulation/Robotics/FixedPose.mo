within Rumoca.Simulation.Robotics;
record FixedPose "Rigid placement with optional three-axis orientation"
  extends Placement;
  final parameter Real yawENU(unit="rad")=Modelica.Constants.pi/2-heading "Counterclockwise from east";
  parameter Real orientation[4]={cos(yawENU/2),0,0,sin(yawENU/2)}
    "Scalar-first quaternion from the forward-left-up frame to ENU";
end FixedPose;
