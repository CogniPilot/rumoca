within Rumoca.Tests;
model MicroduckBatteryTests "MicroDuck two-cell pack under a constant load against its closed-form response"
  import C = Rumoca.Systems.Humanoid.Microduck.Components;
  constant Real current = 2 "Constant load [A]";
  constant Real tolerance = 1e-6;
  C.Battery2S battery(iLoad = current);
  Real expectedSoc, expectedRC1, expectedRC2, expectedOcv;
equation
  // Datasheet values, written out so a changed parameter fails: two NP-F550 cells, 2.6 Ah each,
  // 0.05 ohm per cell split 0.7, 0.2 and 0.1 between the ohmic and two RC branches of 60 s and 10 s.
  expectedSoc = .68 - current*time/9360;
  expectedRC1 = .02*current*(1 - exp(-time/60));
  expectedRC2 = .01*current*(1 - exp(-time/10));
  expectedOcv = 2*4.2*C.batteryOcvRatio(expectedSoc);
  assert(abs(C.batteryOcvRatio(.65) - .871) < 1e-12 and abs(C.batteryOcvRatio(.625) - .863) < 1e-12,
    "the OCV ratio interpolates the table");
  assert(C.batteryOcvRatio(-1) == .595 and C.batteryOcvRatio(2) == 1, "the OCV ratio clamps outside 0..1");
  assert(abs(battery.soc - expectedSoc) < tolerance, "charge falls at the load current over the capacity");
  assert(abs(battery.vRC1 - expectedRC1) < tolerance and abs(battery.vRC2 - expectedRC2) < tolerance,
    "each polarization branch charges with its own time constant");
  assert(abs(battery.vTerminal - (expectedOcv - .07*current - expectedRC1 - expectedRC2)) < 1e-5,
    "terminal voltage is OCV less the ohmic and polarization drops");
  annotation(experiment(StopTime = 30));
end MicroduckBatteryTests;
