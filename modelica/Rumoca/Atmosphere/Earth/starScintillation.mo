// SPDX-License-Identifier: Apache-2.0
within Rumoca.Atmosphere.Earth;
function starScintillation "Repeatable visual approximation of stellar scintillation"
  input Real time_s;
  input Integer starId "Stable catalog ID";
  input Real elevationSine;
  input Real atmosphereFraction "Turbulent air remaining above the observer, 0 through 1";
  input Real clearAirStrength = 0.06 "Relative fluctuation scale at zenith";
  input Real loopPeriod_s(min=1) = 120;
  output Real intensityGain "Multiply a point star's catalog brightness by this value";
protected
  constant Real twoPi = 2*Modelica.Constants.pi;
  Real phase;
  Real seed;
  Real lowSky;
  Real slowGain;
  Real fastGain;
  Real amplitude;
algorithm
  phase := twoPi*mod(time_s/loopPeriod_s,1);
  seed := mod(abs(starId)*0.6180339887498949,1);
  lowSky := 1-min(1,max(0,elevationSine));
  // The apparent low-frequency variation is stronger towards the horizon.
  // Dravins et al. (1997), PASP 109, 173–207, doi:10.1086/133872.
  slowGain := 0.58*sin((47+integer(29*seed))*phase+twoPi*seed)
    +0.42*sin((83+integer(43*seed))*phase+twoPi*mod(7*seed,1));
  fastGain := sin((217+integer(97*seed))*phase+twoPi*mod(13*seed,1));
  amplitude := min(0.35,max(0,clearAirStrength)*(1+2.5*lowSky))*min(1,max(0,atmosphereFraction));
  intensityGain := 1+amplitude*((0.62+0.32*lowSky)*slowGain+(0.38-0.32*lowSky)*fastGain);
  annotation(Documentation(info="<html>
<p>Multiply the catalog flux by the returned gain. Keep the same star identifier across
samples and pass time in seconds. The pattern repeats after 120 s by default. At zero
atmospheric fraction the gain is exactly one, which gives a reference for comparing
the clear and turbulent views.</p>
</html>"));
end starScintillation;
