within RumPakStd.Worlds.Outdoor.Ocean.ShipwreckFlow;
model StartupResponse "Superpose two unit-current pressure projections on a fixed mesh"
  input Real speed(unit="m/s");
  input Real bearing(unit="deg") "Direction of travel clockwise from north";
  input Real eastResponse[6], northResponse[6] "Velocity and curl for unit inflows";
  output Real field[6];
equation
  field = speed * (sin(bearing * 3.141592653589793 / 180) * eastResponse
                 + cos(bearing * 3.141592653589793 / 180) * northResponse);
end StartupResponse;
