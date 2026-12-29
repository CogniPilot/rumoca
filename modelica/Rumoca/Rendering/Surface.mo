// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model Surface "One rasterized surface sample with linear color and directional lighting"
  input Real red;
  input Real green;
  input Real blue;
  input Real normalUp "Dot product of the unit surface normal and world up";
  input Real facing "Dot product of the unit surface normal and the light direction";
  input Real emission "Additional self-illumination as a fraction of the surface color";
  input Real sandWeight "Weight of the photoscanned sand material";
  input Real shoreElevation "Sample height above the mean water level in metres";
  input Real waterPath "Distance the view ray travels in water, in metres";
  input Real objectDepth "Depth of the surface sample below water, in metres";
  input Real waterLight "Unattenuated fill color of the water";
  input Real lampLight "Illumination from local survey lights";
  input Real east "East coordinate of the sample in metres";
  input Real north "North coordinate of the sample in metres";
  input Real waveTime "Time in seconds for moving sunlight caustics";
  input Real fabricOpacity "Cloth opacity, or zero for a surface without woven fabric";
  input Real fabricHeight "Normalized height of the weave and seams";
  input Real printRed "Linear red of the printed decal";
  input Real printGreen "Linear green of the printed decal";
  input Real printBlue "Linear blue of the printed decal";
  input Real printCoverage "Fraction of the surface sample covered by printed ink";
  output Real outRed;
  output Real outGreen;
  output Real outBlue;
protected
  Real linearRed;
  Real linearGreen;
  Real linearBlue;
  Real illumination;
  Real dryBand;
  Real sandLight;
  Real materialRed;
  Real materialGreen;
  Real materialBlue;
  Real ambient;
  Real transmission[3];
  Real waterColor[3];
  Real caustics;
  Real phaseA;
  Real phaseB;
  Real phaseC;
  Real fabric;
  Real fabricAmount;
  Real fabricLight;
  Real thinLight;
equation
  fabric = min(1,max(0,(fabricOpacity-0.43)/0.49));
  fabricAmount = fabric^2*(3-2*fabric);
  fabricLight = 1+fabricAmount*min(0.24,max(-0.5,(fabricHeight-0.87)*1.85));
  thinLight = 0.095*fabricAmount*min(1,max(0,(fabricHeight-0.57)/0.34))*max(0,-facing);
  illumination = 0.48 + 0.18*normalUp + 0.64*max(0, facing) + emission + thinLight;
  dryBand = min(1, max(0, (shoreElevation-0.03)/0.57));
  sandLight = 0.66+0.34*dryBand^2*(3-2*dryBand);
  materialRed = (1-sandWeight)*fabricLight*((1-printCoverage)*red+printCoverage*printRed)
    +sandWeight*sandLight*(0.72*1.8*red+0.28*0.66);
  materialGreen = (1-sandWeight)*fabricLight*((1-printCoverage)*green+printCoverage*printGreen)
    +sandWeight*sandLight*(0.72*1.65*green+0.28*0.53);
  materialBlue = (1-sandWeight)*fabricLight*((1-printCoverage)*blue+printCoverage*printBlue)
    +sandWeight*sandLight*(0.72*1.45*blue+0.28*0.34);
  phaseA = 4.8*east+2.2*north-2.1*waveTime;
  phaseB = 1.5*east-5.3*north-1.7*waveTime;
  phaseC = 2.9*east+4.1*north+1.3*waveTime;
  caustics = 1.5*min(1,4*objectDepth)*exp(-0.18*objectDepth-0.10*waterPath)*waterLight*max(0,facing)
    *max(0,1.0-abs(cos(phaseA)+0.65*cos(phaseB)+0.4*cos(phaseC))*2.6)^3;
  ambient = illumination*exp(-0.085*objectDepth)+lampLight+caustics;
  transmission[1] = exp(-0.19*waterPath);
  transmission[2] = exp(-0.090*waterPath);
  transmission[3] = exp(-0.057*waterPath);
  waterColor[1] = 0.002*waterLight;
  waterColor[2] = 0.112*waterLight;
  waterColor[3] = 0.162*waterLight;
  linearRed = min(1,max(0,materialRed*ambient*transmission[1]+waterColor[1]*(1-transmission[1])));
  outRed = linearRed^(1/2.2);
  linearGreen = min(1,max(0,materialGreen*ambient*transmission[2]+waterColor[2]*(1-transmission[2])));
  outGreen = linearGreen^(1/2.2);
  linearBlue = min(1,max(0,materialBlue*ambient*transmission[3]+waterColor[3]*(1-transmission[3])));
  outBlue = linearBlue^(1/2.2);
end Surface;
