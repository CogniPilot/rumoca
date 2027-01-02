within RumPakStd.Worlds.Ocean.ShipwreckFlow;
model StartupResponse "Superpose two unit-current pressure projections on a fixed mesh"
  input Real speed(unit="m/s");
  input Real bearing(unit="deg") "Direction of travel clockwise from north";
  input Real eastResponse[6], northResponse[6] "Velocity and curl for unit inflows";
  output Real field[6];
equation
  field = speed * (sin(bearing * 3.141592653589793 / 180) * eastResponse
                 + cos(bearing * 3.141592653589793 / 180) * northResponse);
  annotation(Documentation(info="<html>
<p>Supply speed in m/s and bearing in degrees clockwise from north. Each response has six
components. At 0 degrees and 2 m/s the result is twice <code>northResponse</code>. At
90 degrees it is twice <code>eastResponse</code> up to roundoff. Both inputs must use
the same component order.</p>
</html>"));
end StartupResponse;
