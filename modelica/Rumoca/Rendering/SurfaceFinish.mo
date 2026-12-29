// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model SurfaceFinish "View-dependent metallic reflection and clear glazing over a lit sample"
  input Real red, green, blue "Linear base color";
  input Real litRed, litGreen, litBlue "Diffuse lighting";
  input Real skyRed, skyGreen, skyBlue "Sky sampled along the reflected viewing ray";
  input Real metal, rough, opacity "glTF metallic factor, perceptual roughness and opacity";
  input Real viewCos, lightCos "Signed view cosine (negative inside) and illuminated normal cosine";
  input Real reflectedUp, reflectedSun, sunUp;
  output Real outRed, outGreen, outBlue, outAlpha;
protected
  Real r, m, grazing, sky, day, floorLight, smoothness, glint, width, gain;
  Real glazing, outerFace, pane, offset, sunlight, warm, lobe, litFace;
  Real scatter, shoulder;
  Real diffuse, reflected, mirror, specRed, specGreen, specBlue;
equation
  r = min(1,max(0.045,rough));
  m = min(1,max(0,metal));
  day = min(1,max(0,(sunUp+0.09)*4));
  sky = min(1,max(0,0.5+reflectedUp/(0.08+0.9*r)));
  floorLight = 0.002+day*(0.084+0.068*max(0,reflectedUp+1));
  smoothness = (1-r)*(1-r);
  grazing = (1-min(1,abs(viewCos)))^5;
  // Clear, polished exterior faces pick up the solar disc and its wider sky aureole.
  // Keep the transmissive side clear when looking out through the glazing.
  glazing = min(1,max(0,(opacity-0.10)*7))*min(1,max(0,(1-opacity)*4))*(1-m);
  outerFace = min(1,max(0,viewCos*60));
  pane = glazing*outerFace;
  mirror = (0.042+0.958*grazing)*(0.27+0.73*smoothness)*(1-glazing+pane)
    +0.091*pane*(1-grazing)*smoothness;
  width = 0.00034+1.35*r^4;
  offset = max(0,1-reflectedSun);
  gain = width/(width+offset);
  sunlight = min(1,max(0,sunUp*40));
  warm = exp(-7*max(0,sunUp));
  lobe = (width+0.005)/(width+0.005+offset);
  litFace = min(1,30*max(0,lightCos));
  scatter = max(0,1-16*max(0,-lightCos));
  shoulder = (width+0.019)/(width+0.019+offset);
  glint = min(1,5*max(0,sunUp))*max(0,lightCos)*gain*gain*
    min(17,0.065/width)*smoothness*(1-glazing)
    +pane*sunlight*smoothness*(litFace*(15*gain*gain+1.8*lobe*lobe)
    +scatter*(0.48+1.45*warm)*shoulder*shoulder);
  outAlpha = opacity+(1-opacity)*min(1,mirror+(0.19+0.62*pane)*glint);
  reflected = (1-m)*mirror/max(0.05,outAlpha)+m*(0.38+0.62*smoothness);
  diffuse = (1-0.78*m)*(1-mirror)*opacity/max(0.05,outAlpha);
  specRed = (1-m)+m*(red+(1-red)*grazing);
  specGreen = (1-m)+m*(green+(1-green)*grazing);
  specBlue = (1-m)+m*(blue+(1-blue)*grazing);
  outRed = litRed*diffuse+specRed*(reflected*(sky*skyRed+(1-sky)*floorLight)+glint);
  outGreen = litGreen*diffuse+specGreen*(reflected*(sky*skyGreen+(1-sky)*floorLight)+(0.94-0.29*pane*warm)*glint);
  outBlue = litBlue*diffuse+specBlue*(reflected*(sky*skyBlue+(1-sky)*floorLight)+(0.83-0.74*pane*warm)*glint);
end SurfaceFinish;
