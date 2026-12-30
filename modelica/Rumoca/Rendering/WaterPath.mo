within Rumoca.Rendering;
model WaterPath "Underwater distance on an eye ray across a local air and water interface"
  input Real eyeHeight, pointHeight, range_m, sunUp;
  output Real path, depth, fill, haze;
protected
  Real lowEnd, highEnd, ratio, sun;
equation
  lowEnd=min(eyeHeight,pointHeight);
  highEnd=max(eyeHeight,pointHeight);
  ratio=min(1,max(0,-lowEnd/max(0.000001,highEnd-lowEnd)));
  path=ratio*range_m;
  depth=max(0,-pointHeight);
  sun=min(1,max(0,(sunUp+0.16)/0.43));
  fill=0.028+0.972*sun*sun*(3-2*sun);
  haze=1-exp(-max(0,range_m-path)*0.00018);
end WaterPath;
