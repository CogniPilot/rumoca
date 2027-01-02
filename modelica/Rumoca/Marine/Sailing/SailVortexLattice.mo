within Rumoca.Marine.Sailing;
package SailVortexLattice = CFD.VortexLattice "Compatibility name for the shared steady aerodynamic solver"
  annotation(Documentation(info="<html>
<p>This name gives sailing models access to
<a href=\"modelica://Rumoca.CFD.VortexLattice\">VortexLattice</a>. In
<a href=\"modelica://Rumoca.Marine.Sailing.Sailboat\">Sailboat</a>, the mainsail and jib
panels enter one <a href=\"modelica://Rumoca.CFD.VortexLattice.solve\">solve</a> call so
each sail affects the air at the other. Keep the panel corners, relative velocities
and active flags in the same order when combining sails.</p>
</html>"));
