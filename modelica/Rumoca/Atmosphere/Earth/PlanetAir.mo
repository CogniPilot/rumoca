// SPDX-License-Identifier: Apache-2.0
within Rumoca.Atmosphere.Earth;
model PlanetAir "Single-scattering air and a finite cloud layer"
  input Real height_m, step_m "Altitude and length of a ray segment";
  input Real planetRadius_m "Equatorial reference radius";
  input Real solarZenithCosine, scatteringCosine;
  input Real cloudHeight "Height as a fraction of the cloud layer thickness";
  input Real moisture, storm "Sampled cloud noise and weather";
  input Real satelliteCloud, detailWeight "Satellite cloud coverage and local volume detail weight";
  input Real cloudThickness_m;
  output Real throughRed, throughGreen, throughBlue "Segment transmittance";
  output Real lightRed, lightGreen, lightBlue "Segment in-scattering";
  output Real groundLight;
protected
  Real molecular, aerosol, sunAirMass, sunlight, horizonCosine, lightPhase, rayleigh, mie;
  Real basePhase, edge, condensation, density, satelliteDensity, sunAbove;
  Real airThroughRed, airThroughGreen, airThroughBlue, cloudThrough, cloudLight;
  Real rayleighRed, rayleighGreen, rayleighBlue, aerosolDepth, aerosolSource;
equation
  molecular = exp(-max(0,height_m)/8000);
  aerosol = exp(-max(0,height_m)/1200);
  horizonCosine = -sqrt(max(0,min(1,2*height_m/planetRadius_m)));
  lightPhase = min(1,max(0,(solarZenithCosine-horizonCosine+0.006)/0.018));
  sunAbove = lightPhase^2*(3-2*lightPhase);
  sunAirMass = 1/max(0.045,solarZenithCosine+0.045);
  sunlight = sunAbove*exp(-0.115*molecular*sunAirMass);
  // Surface radiance is scaled by incident irradiance divided by pi.
  // The scattering phase functions therefore carry pi, rather than 4*pi.
  rayleigh = 0.1875*(1+scatteringCosine^2);
  mie = 0.0575/max(0.08,1.55-1.48*scatteringCosine)^1.5;
  rayleighRed = 5.8e-6*molecular;
  rayleighGreen = 13.6e-6*molecular;
  rayleighBlue = 33.1e-6*molecular;
  aerosolDepth = 5e-6*aerosol;
  aerosolSource = 0.9*aerosolDepth*mie;
  airThroughRed = exp(-step_m*(rayleighRed+aerosolDepth));
  airThroughGreen = exp(-step_m*(rayleighGreen+aerosolDepth));
  airThroughBlue = exp(-step_m*(rayleighBlue+aerosolDepth));
  basePhase = min(1,max(0,cloudHeight/0.16));
  edge = 0.592+0.23*cloudHeight^2+0.11*(1-basePhase^2*(3-2*basePhase))-0.14*storm;
  condensation = min(1,max(0,(moisture-edge+0.047)/0.111));
  density = condensation^2*(3-2*condensation);
  satelliteDensity = -log(max(0.04,1-0.96*satelliteCloud))
    *6*cloudHeight*(1-cloudHeight)/max(1,cloudThickness_m);
  cloudThrough = exp(-step_m*(0.018*density*detailWeight+satelliteDensity*(1-detailWeight)));
  cloudLight = (1-cloudThrough)*(0.006+sunAbove*(0.27+0.66*cloudHeight+0.09*mie)*(1-0.32*storm));
  throughRed = airThroughRed*cloudThrough;
  throughGreen = airThroughGreen*cloudThrough;
  throughBlue = airThroughBlue*cloudThrough;
  lightRed = (1-airThroughRed)*sunlight*(rayleighRed*rayleigh+aerosolSource)
    /max(1e-10,rayleighRed+aerosolDepth)+airThroughRed*cloudLight;
  lightGreen = (1-airThroughGreen)*sunlight*(rayleighGreen*rayleigh+aerosolSource)
    /max(1e-10,rayleighGreen+aerosolDepth)+airThroughGreen*cloudLight;
  lightBlue = (1-airThroughBlue)*sunlight*(rayleighBlue*rayleigh+aerosolSource)
    /max(1e-10,rayleighBlue+aerosolDepth)+airThroughBlue*cloudLight;
  groundLight = 0.006+sunAbove*(0.10+0.95*max(0,solarZenithCosine));
  annotation(Documentation(info="<html>
<p>Supply a positive planet radius, altitude, nonnegative segment length and cloud
thickness in metres. Use cosines for both angles. Within the cloud layer,
<code>cloudHeight</code> runs from 0 at the base to 1 at the top. A
<code>detailWeight</code> of 0 selects satellite density and 1 selects local detail.</p>
<p>For each colour, multiply the incoming light by the segment transmittance and add the
in-scattered light. As a check, a zero-length segment transmits all three channels and
adds no light.</p>
</html>"));
end PlanetAir;
