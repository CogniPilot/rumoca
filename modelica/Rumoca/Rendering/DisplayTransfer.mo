within Rumoca.Rendering;
model DisplayTransfer "IEC 61966-2-1 sRGB output for a linear RGB sample on a standard-range display"
  input Real r,g,b;
  output Real red,green,blue;
protected
  Real lr,lg,lb;
equation
  lr=min(1,max(0,r));
  lg=min(1,max(0,g));
  lb=min(1,max(0,b));
  red=noEvent(if lr<=0.0031308 then 12.92*lr else 1.055*lr^(1/2.4)-0.055);
  green=noEvent(if lg<=0.0031308 then 12.92*lg else 1.055*lg^(1/2.4)-0.055);
  blue=noEvent(if lb<=0.0031308 then 12.92*lb else 1.055*lb^(1/2.4)-0.055);
end DisplayTransfer;
