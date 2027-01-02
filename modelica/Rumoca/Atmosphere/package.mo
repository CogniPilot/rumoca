// SPDX-License-Identifier: Apache-2.0
within Rumoca;
package Atmosphere "Atmospheric composition and optical transport"
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.Atmosphere.Earth.PlanetAir\">PlanetAir</a> to estimate
light transmitted and scattered along one segment of a viewing ray. For a point star,
<a href=\"modelica://Rumoca.Atmosphere.Earth.starScintillation\">starScintillation</a>
gives a time-dependent multiplier for catalog brightness. Both are visual
approximations. Supply weather and geometry separately.</p>
</html>"));
end Atmosphere;
