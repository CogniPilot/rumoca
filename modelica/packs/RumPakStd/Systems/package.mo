within RumPakStd;
package Systems "Reusable systems for standard simulation worlds and entities"
  extends Modelica.Icons.Package;

  partial model Sounding "Scenario with a hull-mounted sounder and an independently sampled range system"
    extends Rumoca.Simulation.Robotics.InteractiveScenario;
    input Real sonar(min=0,max=1)=0 "Active sonar";
    parameter Real transducer[3]={0,0,-.24} "Mount in body FLU, metres";
    parameter Real fanDepression=.42 "Downward tilt of the sonar fan";
    Rumoca.Marine.Sensors.DepthSounder sounder(id=1,offset=transducer,depression=fanDepression);
    RangeReturns acoustic(nRays=sounder.nRays,directions=sounder.directions,period=.25,
      nearRange=.05,farRange=32,enabled=sonar);
    output Real echoes[sounder.count]=sounder.ranges;
    output Real scanTime=acoustic.stamp;
    output Real sounderDepth=sounder.below;
    output Real closestEcho=sounder.nearest;
  equation
    connect(system.rendered,sounder.mount);
    connect(sounder.sensed,acoustic.sensor);
    annotation(Documentation(info="<html>
<p>Extend this scenario to mount a
<a href=\"modelica://Rumoca.Marine.Sensors.DepthSounder\">depth sounder</a>
on a vessel. Set <code>transducer</code> in metres along the vessel's
forward, left and up axes and <code>fanDepression</code> in radians below
the horizontal. See <a href=\"modelica://RumPakStd.Entities.Piccard.Dive\">Piccard</a>
for a mount that also depends on vessel power.</p>
<p>Set <code>sonar</code> to 1 to enable scans. By default the
<a href=\"modelica://RumPakStd.Systems.RangeReturns\">range system</a>
samples every 0.25 seconds from 0.05 to 32 m. Read <code>scanTime</code>
to tell when a new scan arrives. <code>echoes</code> lists the forward
fan from port to starboard and <code>closestEcho</code> is its nearest hit.</p>
<p><code>sounderDepth</code> uses a separate set of four downward beams.
A zero means at least one beam lacks a valid return. Individual fan
echoes also use zero for a missing return.</p>
</html>"));
  end Sounding;
  annotation(__rumoca(ECS="systems"),
    Documentation(info="<html>
<p>These systems connect pack entities to a world.
<a href=\"modelica://RumPakStd.Systems.GroundPlacement\">GroundPlacement</a> uses terrain
contact for a passive body. <a href=\"modelica://RumPakStd.Systems.Sounding\">Sounding</a>
pairs a hull-mounted sensor with a separate range calculation.</p>
</html>"));
end Systems;
