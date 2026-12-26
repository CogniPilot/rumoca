within RumPakStd.Entities.LivoxMid360;
model Plant "Mounted lidar with ordered, decimated range samples"
  extends Rumoca.Simulation.Robotics.MountedEntity;
  parameter Integer azimuths(min=1)=36;
  parameter Real elevation[:](each unit="deg")={-7,0,15,32,52};
  final parameter Integer nRays=azimuths*size(elevation,1);
  final parameter Real directions[nRays,3]=pattern(azimuths,elevation);
  Rumoca.Simulation.Robotics.SensedPort sensed(final nTruth=nRays);
  output Real ranges[nRays](each unit="m") "Elevation first, then counterclockwise from forward. Zero means no return";
  function pattern
    input Integer n;
    input Real angles[:];
    output Real rays[n*size(angles,1),3];
  protected
    Real a,b;
  algorithm
    for j in 1:size(angles,1) loop
      b:=angles[j]*Modelica.Constants.pi/180;
      for i in 1:n loop
        a:=2*Modelica.Constants.pi*(i-1)/n;
        rays[(j-1)*n+i,:]:={cos(b)*cos(a),cos(b)*sin(a),sin(b)};
      end for;
    end for;
  end pattern;
equation
  rendered.nLinks=0;
  sensed.pose.r=rendered.pose.r;
  sensed.pose.q=rendered.pose.q;
  ranges=sensed.truth;
end Plant;
