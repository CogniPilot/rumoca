within Rumoca.Astronomy;
block Type2StateQuery "Position and velocity from one decoded SPK type 2 record"
  parameter Integer coefficientCount(min=1)=13 "Number of Chebyshev coefficients per axis, fixed at translation";
  parameter Real coefficients[3,coefficientCount]=zeros(3,coefficientCount) "Cartesian coefficients in km, by axis then degree";
  parameter Real midpoint(unit="s")=0 "Record midpoint in J2000 TDB seconds";
  parameter Real radius(unit="s")=172800 "Positive record half-duration";
  input Real tdb(unit="s") "TDB epoch within the validated record";
  output Real px(unit="m"),py(unit="m"),pz(unit="m");
  output Real vx(unit="m/s"),vy(unit="m/s"),vz(unit="m/s");
protected
  Real x=(tdb-midpoint)/radius;
equation
  (px,vx)=spkType2Axis(x,radius,coefficients,1);
  (py,vy)=spkType2Axis(x,radius,coefficients,2);
  (pz,vz)=spkType2Axis(x,radius,coefficients,3);
  annotation(Documentation(info="<html>
<p>Bind one decoded coefficient table in kilometres as a parameter. The default table
contains only zeros. Drive <code>tdb</code> in TDB seconds from J2000 within one
positive <code>radius</code> of the midpoint. The caller must select a new record
outside that interval.</p>
<p>For a function call that checks the time bounds and returns position and velocity
vectors, see <a href=\"modelica://Rumoca.Astronomy.spkType2State\">spkType2State</a>.</p>
</html>"));
end Type2StateQuery;
