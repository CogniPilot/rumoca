within RumPakStd.Entities;
package PilothouseSloop "Fin-keel pilothouse sloop with a single hull"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>Use <a href='modelica://RumPakStd.Entities.PilothouseSloop.Sail'>Sail</a> to steer a single-hull fin-keel sloop. Positive
<code>helm</code> turns to port. Use <code>winch</code> to change the
mainsheet payout and <code>vang</code> to adjust boom restraint. To study
trim, hold the helm steady and compare <code>payout</code>, <code>heel</code>,
<code>speed</code> and apparent wind angle <code>angle</code>.</p>
<p><a href='modelica://RumPakStd.Entities.PilothouseSloop.Plant'>Plant</a> selects the monohull configuration of the shared sailboat model.
<a href='modelica://RumPakStd.Entities.PilothouseSloop.System'>System</a> supplies wind, waves, current and hull contact loads. The
<code>sailVortexLattice</code> input selects the panel method at 0, a
steady lattice at 1 or an unsteady lattice at 2. Check
<code>activeSailAerodynamics</code> to see which method the solver
accepted after checking the lattice conditioning.</p>
</html>"));
end PilothouseSloop;
