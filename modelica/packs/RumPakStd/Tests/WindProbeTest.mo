within RumPakStd.Tests;
model WindProbeTest "An aircraft crossing a tile seam sees the same wind as a vessel"
  import Weather = Rumoca.Marine.Environment;
  Real east = -3 + 18*time;
  Real north = 291 - 27*time;
  Weather.MarineWind sea(meanEast=4,meanNorth=2,east=east,north=north,
    droneEast=east,droneNorth=north);
  Weather.WindProbe flight(meanEast=4,meanNorth=2,east=east,north=north,
    droneEast=east,droneNorth=north);
equation
  when sample(0.015,0.03) then
    assert(sum((flight.boatWind - sea.boatWind).^2) < 1e-20,
      "The local probe must match bilinear interpolation of the full wind grid");
  end when;
  annotation(experiment(StopTime=0.6));
end WindProbeTest;
