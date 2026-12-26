within RumPakStd.Worlds.PurdueAirport;
model Tower "Select recorded simulator traffic calls when the pilot contacts tower"
  input Real request "Increasing pilot calls";
  input Real localizerVisible;
  input Real glideSlopeVisible;
  input Real distance(unit="m");
  input Real wheelLoad(unit="N");
  output Real call "1 takeoff, 2 approach, 3 land, 4 go around";
  output Real transmission "Trigger for the selected call";
equation
  call=if request<=0 then 0 elseif wheelLoad>4000 and distance<=0 then 1
    elseif localizerVisible>0 and distance>4500 then 2
    elseif localizerVisible>0 and glideSlopeVisible>0 then 3 else 4;
  transmission=request;
end Tower;
