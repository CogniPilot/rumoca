within Rumoca.Marine.Environment;
partial model SpectralSurface "World water field with a sampled wind sea and continuously travelling swell"
  constant Integer nGrid=SpectralSea.N;
  parameter Real swellBearing=SpectralSea.swellBearing;
  HarborWater boatWater "Incident wave grid, tide and local current at the observation point";
  Real swellK=SpectralSea.swellWaveNumber(boatWater.seaState);
  Real swellOmega=sqrt(Modelica.Constants.g_n*swellK*tanh(swellK*boatWater.waterDepth));
  output Real shortWaves[12,4]=SpectralSea.shortWaves(
    time+boatWater.seaClockOffset,boatWater.windSpeed,boatWater.waterDepth);
  output Real swell[4] "Amplitude [m], phase at ENU origin [rad], east and north wavevector [rad/m]";
  discrete output Real waterStamp(start=0,fixed=true) "Time of the latest hull and wake update [s]";
  output Real waterFraction "Progress to the next hull sample";
equation
  swell={SpectralSea.swellHeight(boatWater.seaState),-swellOmega*(time+boatWater.seaClockOffset),
    swellK*cos(swellBearing),swellK*sin(swellBearing)};
  when sample(0,0.1) then
    waterStamp=time;
  end when;
  waterFraction=min(1,max(0,(time-waterStamp)/0.1));
  annotation(Documentation(info="<html>
<p>This partial model combines a sampled wind sea with a travelling swell. The four swell
entries are amplitude in metres, phase at the origin in radians and the east and north
wave numbers in rad/m. To obtain the phase elsewhere, add the dot product of the
horizontal position in metres and those two wave numbers.</p><p>Surface frame version 1. A renderer reads <code>swell</code> and <code>boatWater.tide</code> at each committed pose. <code>boatWater.tile</code> holds the 32 by 32 periodic elevation perturbation in metres. Read it on changes to <code>boatWater.gridStamp</code>. Successive columns run east, rows run north, with two metres between samples and the first sample at the world origin. <code>elevationAt</code> defines wrapping and interpolation. Neither tide nor the independent swell is baked into the tile.</p></html>"));
end SpectralSurface;
