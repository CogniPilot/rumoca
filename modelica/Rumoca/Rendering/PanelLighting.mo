within Rumoca.Rendering;
model PanelLighting "Integral backlighting, key travel and warning lamp response"
  input Real dimmer(min=0,max=1) "Instrument backlight rheostat";
  input Real flood(min=0,max=1) "Console flood light";
  input Real pushed(min=0,max=1);
  input Real selected(min=0,max=1);
  input Real hovered(min=0,max=1);
  input Real warning(min=0,max=1);
  input Real master(min=0,max=1);
  input Real test(min=0,max=1);
  output Real red "Linear emissive radiance";
  output Real green;
  output Real blue;
  output Real inkRed;
  output Real inkGreen;
  output Real inkBlue;
  output Real travel(unit="m");
protected
  Real lamp;
  Real keyLight;
  Real lit;
  Real legend;
equation
  lamp = max(warning,test);
  keyLight = dimmer*(0.024+0.17*flood);
  lit = max(selected,test);
  legend = dimmer*(0.19+0.48*lit)+0.55*hovered+0.8*pushed;
  red = keyLight*0.72+0.02*lit+0.07*hovered+0.22*pushed+lamp*1.2;
  green = keyLight*0.92+0.19*lit+0.29*hovered+0.45*pushed+lamp*(0.34-0.29*master);
  blue = keyLight+0.092*lit+0.42*hovered+0.21*pushed+0.004*lamp;
  inkRed = 0.79*legend;
  inkGreen = legend;
  inkBlue = 0.88*legend;
  travel = 0.0025*pushed;
end PanelLighting;
