// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model OceanEnvironment "Analytic sky and water radiance for a camera ray above an ENU ocean"
  input Real eye[3] "Camera position in metres";
  input Real ray[3] "Unit direction from the camera through the pixel";
  input Real sun[3] "Unit direction toward the sun";
  input Real tide "Mean water height in metres";
  input Real waveTime "Time of the world wave field in seconds";
  output Real rgb[3] "Display color";
  output Real distance "Distance to the water, or zero for sky";
protected
  Real viewSun;
  Real zenith;
  Real sunDisk;
  Real planeDistance;
  Real east;
  Real north;
  Real swell;
  Real crossSea;
  Real ripple;
  Real waveHeight;
  Real eastNormal;
  Real northNormal;
  Real normalLength;
  Real waterCosine;
  Real fresnel;
  Real reflectedSun;
  Real glint;
  Real skyVisibility;
equation
  viewSun = max(0,ray[1]*sun[1]+ray[2]*sun[2]+ray[3]*sun[3]);
  zenith = max(0,ray[3])^0.45;
  sunDisk = 0.12*exp(16*log(max(1e-20,viewSun))) + 0.8*exp(1024*log(max(1e-20,viewSun)));

  // Evaluate a height correction and analytic normal at the mean-plane ray hit.
  planeDistance = min(5000,max(0,(eye[3]-tide)/max(0.0001,-ray[3])));
  east = eye[1]+planeDistance*ray[1];
  north = eye[2]+planeDistance*ray[2];
  swell = 0.66*east + 0.43*north - 1.85*waveTime;
  crossSea = -0.72*east + 1.05*north - 2.8*waveTime;
  ripple = 3.8*east + 2.3*north - 5.2*waveTime;
  waveHeight = 0.18*sin(swell) + 0.09*sin(crossSea) + 0.025*sin(ripple);
  eastNormal = -0.1188*cos(swell) + 0.0648*cos(crossSea) - 0.095*cos(ripple);
  northNormal = -0.0774*cos(swell) - 0.0945*cos(crossSea) - 0.0575*cos(ripple);
  normalLength = sqrt(1 + eastNormal^2 + northNormal^2);
  waterCosine = min(1,max(0,-(ray[1]*eastNormal+ray[2]*northNormal+ray[3])/normalLength));
  fresnel = 0.02 + 0.98*(1-waterCosine)^5;
  reflectedSun = max(0,ray[1]*sun[1]+ray[2]*sun[2]+ray[3]*sun[3] +
    2*waterCosine*(eastNormal*sun[1]+northNormal*sun[2]+sun[3])/normalLength);
  glint = 0.32*exp(60*log(max(1e-20,reflectedSun))) + 0.65*exp(320*log(max(1e-20,reflectedSun)));
  skyVisibility = noEvent(if ray[3]<0 and eye[3]>tide then 0 else 1);
  distance = (1-skyVisibility)*min(5000,max(0.01,(eye[3]-tide-waveHeight)/max(0.0001,-ray[3])));
  rgb[1] = min(1,skyVisibility*(0.74-0.51*zenith+sunDisk) +
    (1-skyVisibility)*(0.045+0.605*fresnel+glint));
  rgb[2] = min(1,skyVisibility*(0.82-0.36*zenith+0.84*sunDisk) +
    (1-skyVisibility)*(0.31+0.46*fresnel+0.85*glint));
  rgb[3] = min(1,skyVisibility*(0.89-0.17*zenith+0.62*sunDisk) +
    (1-skyVisibility)*(0.36+0.48*fresnel+0.65*glint));
end OceanEnvironment;
