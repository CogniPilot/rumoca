within Rumoca.Rendering;
model WaterRay "Reflected sky above the surface and Snell's window viewed from below"
  input Real eastSlope, northSlope, eyeEast, eyeNorth, eyeUp;
  output Real east, north, up, fresnel;
protected
  constant Real indexWater=1.333;
  Real below, ratio, nz, nx, ny, dotView, incident, transmitted, rs, rp, scaleView, scaleNormal;
equation
  below=min(1,max(0,-10000*eyeUp));
  ratio=1/indexWater+below*(indexWater-1/indexWater);
  nz=1/sqrt(1+eastSlope*eastSlope+northSlope*northSlope);
  nx=-eastSlope*nz;
  ny=-northSlope*nz;
  dotView=nx*eyeEast+ny*eyeNorth+nz*eyeUp;
  incident=min(1,max(0.001,abs(dotView)));
  transmitted=sqrt(max(0,1-ratio*ratio*(1-incident*incident)));
  rs=(ratio*incident-transmitted)/(ratio*incident+transmitted);
  rp=(incident-ratio*transmitted)/(incident+ratio*transmitted);
  fresnel=(rs*rs+rp*rp)*0.5;
  scaleView=1+below*(ratio-1);
  scaleNormal=(1-below)*2*dotView+below*(transmitted-ratio*incident);
  east=nx*scaleNormal-eyeEast*scaleView;
  north=ny*scaleNormal-eyeNorth*scaleView;
  up=max(0.001,nz*scaleNormal-eyeUp*scaleView);
end WaterRay;
