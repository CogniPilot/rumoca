within Rumoca.Rendering;
model WaterPatch "Bilinear incident sea and long swell sampled from the simulation"
  input Real east,north,eyeEast,eyeNorth,tide,amplitude,phase,ke,kn,column,row,spacing,sw,se,nw,ne;
  output Real height,eastSlope,northSlope;
protected
  Real a,b,p,x,y,r2,nearWeight,swellWeight,projected;
equation
  x=east-eyeEast;
  y=north-eyeNorth;
  r2=x*x+y*y;
  nearWeight=1/(1+r2*r2/81000000);
  swellWeight=1/(1+r2*r2/1600000000);
  a=column-noEvent(floor(column));
  b=row-noEvent(floor(row));
  p=phase+ke*east+kn*north;
  projected=swellWeight*amplitude*cos(p);
  height=tide+swellWeight*amplitude*sin(p)+nearWeight*((1-b)*((1-a)*sw+a*se)+b*((1-a)*nw+a*ne));
  eastSlope=ke*projected+nearWeight*((1-b)*(se-sw)+b*(ne-nw))/spacing;
  northSlope=kn*projected+nearWeight*((1-a)*(nw-sw)+a*(ne-se))/spacing;
end WaterPatch;
