within Rumoca;
package Marine "Surface and submerged marine vehicle simulation"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>Load the Modelica Standard Library alongside Rumoca. Marine extends
<code>Modelica.Icons.Package</code>, which the compiler needs to resolve before
evaluating the example.</p>
<p>To specify a uniform current, start with
<a href=\"modelica://Rumoca.Marine.Environment.CurrentCondition\">CurrentCondition</a>.
A speed of 2 m/s at 90 degrees gives an eastward velocity of {2,0,0} m/s, up to
roundoff. Use <a href=\"modelica://Rumoca.Marine.Environment.Seawater\">Seawater</a>
when density and viscosity should depend on temperature and salt content.</p>
<p>For hull loads, <a href=\"modelica://Rumoca.Marine.Hydrodynamics\">Hydrodynamics</a>
provides local immersion and force calculations.
<a href=\"modelica://Rumoca.Marine.Sailing\">Sailing</a> and
<a href=\"modelica://Rumoca.Marine.Powerboats\">Powerboats</a> combine components into
vessel models. Supply the surrounding water and wind fields according to each model's
inputs.</p>
</html>"));
end Marine;
