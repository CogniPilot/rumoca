within Rumoca.Rendering;
model CloudInterval "Continuous sampling distances measured from the cloud entry point"
  input Real entry_km, exit_km, cursor_km "Distances along the view ray";
  input Real quality "Low, balanced and high use 0, 1 and 2";
  output Real next_km, midpoint_km, path_km, footprint_km;
protected
  Real growth, fine;
equation
  // Keep the first samples short even when the eye is above a distant
  // deck. Grow the filter footprint only as the ray penetrates the volume.
  fine=min(1,max(0,quality-1));
  growth=0.088-0.035*min(1,max(0,quality))-0.019*fine;
  footprint_km=(0.88-0.33*fine+max(0,cursor_km-entry_km))*growth;
  next_km=min(exit_km,cursor_km+footprint_km);
  midpoint_km=(next_km+cursor_km)*0.5;
  path_km=max(0,next_km-cursor_km);
end CloudInterval;
