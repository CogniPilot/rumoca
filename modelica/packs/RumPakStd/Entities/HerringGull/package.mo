within RumPakStd.Entities;
package HerringGull "Flap-gliding herring gull with paired wing strips and a trimming tail"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>Use <a href='modelica://RumPakStd.Entities.HerringGull.Flight'>Flight</a> to study the transition from paddling to flapping flight.
To request takeoff after settling on the water, leave <code>glide</code>
off in manual mode and raise both <code>climb</code> and <code>effort</code> above 0.15. Positive
<code>bank</code> requests a left bank. Set <code>glide</code> to 1 to
suppress flapping, or set <code>patrol</code> to 1 for automatic flight.</p>
<p>Plot <code>immersion</code>, <code>height</code> and <code>power</code>
through takeoff. Height is relative to the local water surface and
<code>speed</code> is airspeed. <a href='modelica://RumPakStd.Entities.HerringGull.Plant'>Plant</a> estimates loads along strips of
each wing and models a trimming tail. The reference bird has a mass of
0.705 kg and a span of 1.35 m. <a href='modelica://RumPakStd.Entities.HerringGull.System'>System</a> samples wind and water at a single
site and supplies contact loads to the body and wings.</p>
</html>"));
end HerringGull;
