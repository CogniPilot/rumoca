within Rumoca.Rendering;
model VisorView "Camera azimuth and backing surface of a conformal flight display"
  input Real directionX, directionZ;
  input Real headOffset(unit="rad");
  input Real width, height, scale;
  output Real bearing, offset, pixelsWide, pixelsHigh, scaleX, scaleY;
protected
  Real ratio;
equation
  bearing = atan2(directionX, -directionZ)*180/3.141592653589793;
  offset = headOffset*180/3.141592653589793;
  ratio = min(2, scale);
  pixelsWide = noEvent(max(1, floor(width*ratio+0.5)));
  pixelsHigh = noEvent(max(1, floor(height*ratio+0.5)));
  scaleX = pixelsWide/max(1,width);
  scaleY = pixelsHigh/max(1,height);
end VisorView;
