// SPDX-License-Identifier: Apache-2.0
within Rumoca.Atmosphere;
package Earth "Earth air and cloud optics"
  annotation(Documentation(info="<html>
<p>The optical models use different measures of height.
<a href=\"modelica://Rumoca.Atmosphere.Earth.PlanetAir\">PlanetAir</a> takes altitude in
metres and a fractional position within a cloud layer.
<a href=\"modelica://Rumoca.Atmosphere.Earth.starScintillation\">starScintillation</a>
takes the fraction of turbulent air above the observer and the sine of the star's
elevation.</p>
</html>"));
end Earth;
