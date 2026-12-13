within Rumoca;
package Simulation "Entities, Components, Systems and Resources: a domain-neutral core and a robotics layer"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://Rumoca.Simulation.Core\">Core</a> assumes no physics: an Entity is an id and what the world
draws (Rendered), Commanded carries commands, a World holds only the data its field functions read, and the Render
System collects what to draw. Field functions take <code>(r, t, data)</code>, so a world can be anything, including
one with its own coordinates and units.</p>
<p><a href=\"modelica://Rumoca.Simulation.Robotics\">Robotics</a> is the Earth-bound layer on top: Body (an Entity
whose pose is ENU with forward-left-up body axes), Sensed and Collidable, and EarthWorld, whose air, water, water
surface and terrain are each a named sentinel until a world provides them. A system reads only the fields it uses, at
its own sites, so a world that lacks one stops that system by name instead of handing it a zero.
<a href=\"modelica://Rumoca.Simulation.Robotics.Scenario\">Robotics.Scenario</a> places a catalog system in an
EarthWorld.</p>
</html>"));
end Simulation;
