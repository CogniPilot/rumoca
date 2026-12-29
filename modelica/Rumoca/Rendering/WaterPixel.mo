within Rumoca.Rendering;
model WaterPixel "Sky radiance, solar glitter and water-column attenuation in linear light"
  input Real skyRed, skyGreen, skyBlue, fresnel, lightCosine, sunUp, eyeUp, range_m;
  output Real red, green, blue, opacity;
protected
  Real below, daylight, sun, glint, specular, path, column, attenuation, opaque, haze;
equation
  below=min(1,max(0,-10000*eyeUp));
  sun=min(1,max(0,(sunUp+0.16)/0.43));
  daylight=0.028+0.972*sun*sun*(3-2*sun);
  glint=daylight*(2.45*exp(-2260*(1-min(1,lightCosine)))+
    0.17*exp(-78*(1-min(1,lightCosine))));
  path=max(0,range_m);
  haze=1-exp(-0.00038*path);
  attenuation=exp(-0.081*path);
  specular=(1-below)*(fresnel+(1-fresnel)*haze*0.94)+below*(1-fresnel)*attenuation;
  column=(1-specular)*daylight;
  opaque=1-below+below*attenuation;
  red=column*(0.009-0.007*below)+specular*skyRed+glint*opaque;
  green=column*(0.153-0.041*below)+specular*skyGreen+0.88*glint*opaque;
  blue=column*(0.20-0.038*below)+specular*skyBlue+0.66*glint*opaque;
  opacity=1-(1-below)*(1-fresnel)*0.19*(1-haze);
end WaterPixel;
