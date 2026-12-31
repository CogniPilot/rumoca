// SPDX-License-Identifier: Apache-2.0
within Rumoca.Marine.Environment;
partial model SwimmerDisplacement "Free-surface line sources from a swimmer's submerged sections"
  output Real wakeHeading(unit="rad");
  output Real wakeForward(unit="m/s"),wakeLateral(unit="m/s") "Velocity relative to the water";
  discrete output Real bowSources[14,6](each start=0,each fixed=true);
protected
  parameter Real wakeStations[7](each unit="m") "Strip boundaries from tail to head";
  parameter Real wakeRadius[7](each unit="m") "Local half widths";
  Real wakePitch(unit="rad");
  Real wakeVolume[2,6](each unit="m3") "Depth-attenuated volumes on port and starboard";
equation
  when sample(0,.1) then
    // A tapered tail returns the flux to the water without a ventilated transom.
    bowSources=BowWavePatch.hullSources({wakeForward,wakeLateral},
      hullSource(0,0,0,0,wakePitch,wakeStations,.25*max(wakeRadius),wakeVolume),
      wakeStations,wakeRadius);
  end when;
end SwimmerDisplacement;
