within Rumoca.Rendering;
model DisplayChart "Survey tint, visible extent and track-up rotation of a cockpit display"
  input Real angle(unit="rad"), radius(unit="m");
  input Real waterRed, waterGreen, waterBlue "sRGB octets";
  output Real turnX, turnY, extent(unit="m");
  output Real red, green, blue "Background water in normalized sRGB";
  output Real shadeRed, shadeGreen, shadeBlue, shadeAlpha;
equation
  turnX = cos(angle);
  turnY = -sin(angle);
  extent = radius*(abs(turnX) + abs(turnY));
  shadeRed = 4;
  shadeGreen = 14;
  shadeBlue = 21;
  shadeAlpha = 0.54;
  red = (waterRed*(1 - shadeAlpha) + shadeRed*shadeAlpha)/255;
  green = (waterGreen*(1 - shadeAlpha) + shadeGreen*shadeAlpha)/255;
  blue = (waterBlue*(1 - shadeAlpha) + shadeBlue*shadeAlpha)/255;
end DisplayChart;
