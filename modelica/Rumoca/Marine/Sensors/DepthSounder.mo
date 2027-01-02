// SPDX-License-Identifier: Apache-2.0
within Rumoca.Marine.Sensors;
model DepthSounder "Mounted sonar with a forward fan and a four-beam bottom lock"
  extends Rumoca.Simulation.Robotics.MountedEntity;
  parameter Integer count(min=3)=25;
  parameter Real halfAngle(unit="rad")=Modelica.Constants.pi/3;
  parameter Real depression(unit="rad")=Modelica.Constants.pi/15;
  final parameter Integer nRays=count+4;
  final parameter Real directions[nRays,3]=pattern(count,halfAngle,depression);
  Rumoca.Simulation.Robotics.SensedPort sensed(final nTruth=nRays);
  output Real ranges[count]=sensed.truth[1:count] "Port to starboard. Zero means no echo";
  output Real bottom[4]=sensed.truth[count+1:nRays];
  output Real below=if min(bottom)>0 then sum(bottom)*cos(Modelica.Constants.pi/8)/4 else 0;
  output Real nearest=closest(ranges);

  function closest
    input Real values[:];
    output Real hit;
  algorithm
    hit:=0;
    for i in 1:size(values,1) loop
      if values[i]>0 and (hit==0 or values[i]<hit) then hit:=values[i];end if;
    end for;
  end closest;

  function pattern
    input Integer n;
    input Real arc,pitch;
    output Real rays[n+4,3];
  protected
    Real a;
  algorithm
    for i in 1:n loop
      a:=arc*(1-2.0*(i-1)/(n-1));
      rays[i,:]:={cos(a)*cos(pitch),sin(a)*cos(pitch),-sin(pitch)};
    end for;
    for k in 1:4 loop
      a:=(k-1)*Modelica.Constants.pi/2;
      rays[n+k,:]:={cos(a)*sin(Modelica.Constants.pi/8),sin(a)*sin(Modelica.Constants.pi/8),-cos(Modelica.Constants.pi/8)};
    end for;
  end pattern;
equation
  rendered.nLinks=0;
  sensed.pose.r=rendered.pose.r;
  sensed.pose.q=rendered.pose.q;
  annotation(Documentation(info="<html>
<p>The fan defaults to 25 beams ordered port to starboard with a half-angle of &pi;/3
radians. Four additional beams determine <code>below</code>. The model projects their
mean slant range vertically only when all four are positive. Otherwise it reports
zero, so check the individual beams before using that value.</p>
</html>"));
end DepthSounder;
