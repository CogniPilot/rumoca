within RumPakStd.Worlds.PurdueAirport;
model Tower "Select recorded simulator traffic calls when the pilot contacts tower"
  model Recordings "Indexed by tower call. The two lead times mark the reply in each pilot recording"
    parameter String calls[4,3]={
      {"takeoff","Falcon One · Lafayette Tower, Falcon One, holding short runway one zero, ready for departure.",
        "Tower · Runway one zero, cleared for takeoff."},
      {"approach","Falcon One · Lafayette Tower, Falcon One, inbound for the ILS runway one zero.",
        "Tower · Continue ILS approach, runway one zero."},
      {"landing","Falcon One · Lafayette Tower, Falcon One, on final for runway one zero.",
        "Tower · Runway one zero, cleared to land."},
      {"go-around","Falcon One · Lafayette Tower, Falcon One, requesting landing instructions.",
        "Tower · Go around."}};
    parameter Real lead[4,2]={{6.29,6.415},{5.94,6.14},{5.365,5.415},{4.99,5.14}};
    parameter String pilots[2,2]={{"Adam",""},{"Sarah","-sarah"}};
    parameter String controllers[2,2]={{"Michael",""},{"Alloy","-alloy"}};
    parameter String starts[3,2]={{"","Start on runway"},{"ils10","Practice ILS final"},{"clouds","Above clouds"}};
    parameter String prefix="tower-", extension=".opus";
  end Recordings;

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
