// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model OceanEnvironment "Water and sky radiance using the live ENU wave field"
  input Real eye[3] "Camera position in metres";
  input Real ray[3] "Unit direction from the camera through the pixel";
  input Real sun[3] "Unit direction toward the sun";
  input Real tide "Mean water height in metres";
  input Real water[4] "Wave height, east slope, north slope, and depth above seabed";
  input Real eyeDepth "Camera depth below the local water surface, in metres";
  input Real surfacePoint[2] "East and north coordinates of the wave sample";
  input Real waveTime "Time in seconds for the optical capillary waves";
  output Real rgb[3] "Display color";
  output Real distance "Distance to the water, or zero for sky";
protected
  Real viewSun;
  Real zenith;
  Real sunDisk;
  Real normalLength;
  Real waterCosine;
  Real fresnel;
  Real reflectedSun;
  Real reflectedUp;
  Real glint;
  Real shallows;
  Real foam;
  Real fog;
  Real oceanWeight;
  Real waterSide;
  Real airDistance;
  Real waterDistance;
  Real windowIntensity;
  Real transmission;
  Real waterLight;
  Real airColor[3];
  Real waterColor[3];
  Real detail;
  Real phaseEast;
  Real phaseNorth;
  Real slopeEast;
  Real slopeNorth;
  Real opticalNormalLength;
  Real incidentCos;
  Real refractedCos2;
  Real refractedCos;
  Real reflectance;
  Real skyZenith;
  Real skyCloud;
  Real daylight;
  Real downwelling;
  Real waterVisibility;
equation
  viewSun = min(1,max(0,ray[1]*sun[1]+ray[2]*sun[2]+ray[3]*sun[3]));
  zenith = max(0,ray[3])^0.45;
  sunDisk = 0.12*exp(16*log(max(1e-20,viewSun))) + 0.8*exp(1024*log(max(1e-20,viewSun)));

  normalLength = sqrt(1 + water[2]^2 + water[3]^2);
  waterCosine = min(1,max(0,(ray[1]*water[2]+ray[2]*water[3]-ray[3])/normalLength));
  fresnel = 0.02 + 0.98*(1-waterCosine)^5;
  reflectedSun = min(1,max(0,ray[1]*sun[1]+ray[2]*sun[2]+ray[3]*sun[3] +
    2*waterCosine*(-water[2]*sun[1]-water[3]*sun[2]+sun[3])/normalLength));
  reflectedUp = min(1,max(0,ray[3]+2*waterCosine/normalLength))^0.45;
  glint = 0.23*exp(48*log(max(1e-20,reflectedSun))) + 0.47*exp(320*log(max(1e-20,reflectedSun)));

  waterSide = noEvent(if eyeDepth>0 then 1 else 0);
  oceanWeight = noEvent(if ray[3]<0 then 1 else 0);
  airDistance = oceanWeight*min(5000,max(0.01,(eye[3]-tide-water[1])/max(0.0001,-ray[3])));
  waterDistance = noEvent(if ray[3]>0 then min(5000,max(0.01,(tide+water[1]-eye[3])/max(0.0001,ray[3]))) else 0);
  distance = (1-waterSide)*airDistance+waterSide*waterDistance;
  // Capillary waves alter the optical normal while the incident wave field
  // supplies height and the lower-frequency slope.
  detail = exp(-0.042*waterDistance);
  phaseEast = 6.6*surfacePoint[1]+3.1*surfacePoint[2]-5.8*waveTime;
  phaseNorth = 4.2*surfacePoint[1]-7.4*surfacePoint[2]-6.4*waveTime;
  slopeEast = water[2]+detail*(0.066*cos(phaseEast)+0.028*cos(phaseNorth));
  slopeNorth = water[3]+detail*(0.031*cos(phaseEast)-0.069*cos(phaseNorth));
  opticalNormalLength = sqrt(1+slopeEast^2+slopeNorth^2);
  incidentCos = min(1,max(0,(-ray[1]*slopeEast-ray[2]*slopeNorth+ray[3])/opticalNormalLength));
  refractedCos2 = 1-1.333^2*(1-incidentCos^2);
  refractedCos = sqrt(max(0,refractedCos2));
  windowIntensity = min(1,max(0,refractedCos2/0.065));
  reflectance = ((1.333*incidentCos-refractedCos)/max(0.001,1.333*incidentCos+refractedCos))^2/2
    + ((incidentCos-1.333*refractedCos)/max(0.001,incidentCos+1.333*refractedCos))^2/2;
  transmission = windowIntensity*(1-reflectance);
  skyZenith = min(1,max(0,1.333*ray[3]+(refractedCos-1.333*incidentCos)/opticalNormalLength))^0.45;
  // Bright, slowly moving variations in sky radiance mapped through the
  // refracted direction make the individual wave facets visible.
  skyCloud = max(0,cos(7*ray[1]+12*ray[3]+5*slopeEast)*cos(9*ray[2]-10*ray[3]+5*slopeNorth));
  daylight = 0.15+0.85*min(1,max(0,(sun[3]+0.10)/0.18));
  waterLight = daylight*exp(-0.045*eyeDepth);
  downwelling = 0.13*max(0,ray[3])^2*waterLight;
  waterVisibility = exp(-0.055*waterDistance)*min(1,max(0,ray[3]/0.14));
  waterColor[1] = waterLight*(0.046+0.03*incidentCos*waterVisibility)+downwelling*0.22
    +waterVisibility*transmission*(0.45-0.24*skyZenith+0.29*skyCloud);
  waterColor[2] = waterLight*(0.37+0.08*incidentCos*waterVisibility)+downwelling*0.70
    +waterVisibility*transmission*(0.33-0.09*skyZenith+0.26*skyCloud);
  waterColor[3] = waterLight*(0.44+0.10*incidentCos*waterVisibility)+downwelling
    +waterVisibility*transmission*(0.27-0.06*skyZenith+0.24*skyCloud);
  shallows = exp(-max(0,water[4])/1.3);
  foam = 0.48*max(0,1-abs(water[4]-0.07)/0.17);
  fog = 1-exp(-airDistance/190);
  airColor[1] = min(1,(1-oceanWeight)*(0.74-0.51*zenith+sunDisk) + oceanWeight*
    (fog*0.74+(1-fog)*((1-foam)*((1-fresnel)*(0.05+0.25*shallows)+fresnel*(0.74-0.51*reflectedUp)+glint)+foam*0.84)));
  airColor[2] = min(1,(1-oceanWeight)*(0.82-0.36*zenith+0.84*sunDisk) + oceanWeight*
    (fog*0.82+(1-fog)*((1-foam)*((1-fresnel)*(0.29+0.34*shallows)+fresnel*(0.82-0.36*reflectedUp)+0.85*glint)+foam*0.92)));
  airColor[3] = min(1,(1-oceanWeight)*(0.89-0.17*zenith+0.62*sunDisk) + oceanWeight*
    (fog*0.89+(1-fog)*((1-foam)*((1-fresnel)*(0.37+0.22*shallows)+fresnel*(0.89-0.17*reflectedUp)+0.65*glint)+foam*0.94)));
  rgb[1] = (1-waterSide)*airColor[1]+waterSide*waterColor[1];
  rgb[2] = (1-waterSide)*airColor[2]+waterSide*waterColor[2];
  rgb[3] = (1-waterSide)*airColor[3]+waterSide*waterColor[3];
end OceanEnvironment;
