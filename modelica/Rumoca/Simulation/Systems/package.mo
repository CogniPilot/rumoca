within Rumoca.Simulation;
package Systems "Reusable Modelica ECS systems"
  extends Modelica.Icons.Package;
  constant Real contactTick(unit="s")=0.01 "Base period for sampled external contacts";
  annotation(Documentation(info="<html>
<p>Connect matching entity ports to the slots of each system.
<a href=\"modelica://Rumoca.Simulation.Examples.TwoBuoys\">TwoBuoys</a> shares one renderer
across two poses, while
<a href=\"modelica://Rumoca.Simulation.Examples.AltimeterOverHill\">AltimeterOverHill</a>
connects a sensor and a terrain provider through the altimetry system.</p>
</html>"));
end Systems;
