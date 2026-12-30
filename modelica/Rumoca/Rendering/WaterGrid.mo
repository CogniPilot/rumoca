within Rumoca.Rendering;
model WaterGrid "Camera-centred water mesh and periodic sampling coordinates in ENU metres"
  input Real eastUnit,northUnit,eyeEast,eyeNorth,period,count;
  output Real east,north,column,row;
protected
  Real e,n,e2,n2;
  WaterQuery.PeriodicCell cell(east=east,north=north,period=period,count=count);
equation
  // Uniform spacing near the camera. Stretch the outer skirt to the horizon.
  e=abs(eastUnit);
  n=abs(northUnit);
  e2=e*e;
  n2=n*n;
  east=noEvent(floor(2*eyeEast+0.5))*0.5+eastUnit*(48+160*e2*e2+6500*e2*e2*e2*e2*e2*e2);
  north=noEvent(floor(2*eyeNorth+0.5))*0.5+northUnit*(48+160*n2*n2+6500*n2*n2*n2*n2*n2*n2);
  column=cell.column;
  row=cell.row;
end WaterGrid;
