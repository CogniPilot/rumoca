within Rumoca.Marine;
package Environment "Wind, displacement wakes, currents and finite-depth spectral waves"
  extends Modelica.Icons.Package;
  constant Real seaDensity(unit="kg/m3")=1025 "Nominal seawater density";
  annotation(Documentation(info="<html>
<p>A horizontal current, surface elevation and local water velocity describe different
properties. Use
<a href=\"modelica://Rumoca.Marine.Environment.CurrentCondition\">CurrentCondition</a>
for a uniform incident velocity and extend
<a href=\"modelica://Rumoca.Marine.Environment.SpectralSurface\">SpectralSurface</a> for
sampled wind waves and continuous swell. The nominal <code>seaDensity</code> is 1025
kg/m³.</p>
</html>"));
end Environment;
