// SPDX-License-Identifier: Apache-2.0
within Rumoca.Weather;
block PlanetQuery "The longest axis of a DE440s position record has 14 coefficients"
  input Real tdb(unit="s"), midpoint(unit="s"), radius(unit="s");
  input Real coefficients[3,14] "One record, zero-padded at higher degrees";
  output Real px(unit="m"),py(unit="m"),pz(unit="m");
  output Real vx(unit="m/s"),vy(unit="m/s"),vz(unit="m/s");
protected
  Real x=(tdb-midpoint)/radius;
equation
  (px,vx)=Rumoca.Astronomy.spkType2Axis(x,radius,coefficients,1);
  (py,vy)=Rumoca.Astronomy.spkType2Axis(x,radius,coefficients,2);
  (pz,vz)=Rumoca.Astronomy.spkType2Axis(x,radius,coefficients,3);
  annotation(Documentation(info="<html>
<p>Supply three rows of coefficients in kilometres, starting at degree zero. Pad higher
degrees with zeros to reach 14 columns. Use TDB seconds from J2000 and a positive
record half-duration. Select a record covering the query time before evaluating.
Outputs are in metres and metres per second.</p>
</html>"));
end PlanetQuery;
