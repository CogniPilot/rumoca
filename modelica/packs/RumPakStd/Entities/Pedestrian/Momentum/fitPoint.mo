within RumPakStd.Entities.Pedestrian.Momentum;
function fitPoint "Shape a rest point or garment in the MHR Y-up metre frame"
  input Real point[3], normal[3], delta[3] "Weighted displacement from the MHR basis";
  input Real proportions[4] "Build, jaw width, nose width, hip width";
  input Real ease "Outward fabric allowance in metres";
  output Real fitted[3];
protected
  Real v[3],chest,pelvis,chin,bridge;
algorithm
  v:=point+delta;
  chest:=exp(-((v[2]-1.28)/.25)^2);
  pelvis:=exp(-((v[2]-.91)/.22)^2);
  chin:=exp(-((v[2]-1.55)/.040)^2);
  bridge:=exp(-(v[1]/.027)^2-((v[2]-1.606)/.031)^2)*min(1,max(0,(v[3]-.066)/.024));
  fitted:={v[1]*(1+.10*proportions[1]*chest+.09*proportions[4]*pelvis+
    .15*proportions[2]*chin+.20*proportions[3]*bridge),
    point[2]+delta[2]*min(1,max(0,min(point[2],restHeight-point[2])/.04)),
    v[3]*(1+.13*proportions[1]*chest)+.010*proportions[3]*bridge}+ease*normal;
end fitPoint;
