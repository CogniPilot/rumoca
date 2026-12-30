within Rumoca.Marine.Environment;
function localWaveElevation "Sample the incident sea plus the hull wave within a smooth radial window"
  input Real total[:,:],hull[:,:],point[2],drift[2],center[2],period;
  output Real elevation;
protected
  Real radial,blend;
algorithm
  radial:=sqrt((point-center)*(point-center))/period;
  blend:=min(1,max(0,(radial-.35)/.14));
  elevation:=elevationAt(total,point[1]-drift[1],point[2]-drift[2],period)
    -blend^2*(3-2*blend)*elevationAt(hull,point[1]-drift[1],point[2]-drift[2],period);
end localWaveElevation;
