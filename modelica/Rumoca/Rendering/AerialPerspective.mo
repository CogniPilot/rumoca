// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model AerialPerspective "Visibility across a terrain surface and beyond its far clip plane"
  input Real eyeHeight_m, rayUp, airRange_m, visibility_m;
  output Real groundWeight "Amount of distant ground haze below the skyline";
  output Real weatherHaze "Additional extinction imposed by the weather";
protected
  Real slope, visibility, start_m, end_m, fraction;
equation
  slope=min(1,max(0,-rayUp/min(0.18,max(0.001,eyeHeight_m/60000))));
  groundWeight=slope*slope*(3-2*slope);
  visibility=max(1,visibility_m);
  start_m=min(1200,visibility*0.025);
  end_m=min(23000,visibility*0.62);
  fraction=min(1,max(0,(airRange_m-start_m)/(end_m-start_m)));
  weatherHaze=fraction*fraction*(3-2*fraction);
end AerialPerspective;
