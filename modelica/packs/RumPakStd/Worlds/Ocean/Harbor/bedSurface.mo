within RumPakStd.Worlds.Ocean.Harbor;
function bedSurface "Sand, reef and harbor bed normals and gaps for one bounded patch"
  extends Rumoca.Simulation.Robotics.Fields.SurfaceSamples;
  import Shore=Rumoca.Marine.Sailing.Shore;
protected
  Boolean candidates[46];
  Real upper;
algorithm
  surface:=fill({0,0,1,1},size(points,1));
  if bedClear(origin,radius,t,data) then return;end if;
  (candidates,upper):=Shore.rockCandidates(origin,radius);
  upper:=max(upper,Shore.sandHeightUpperBound(origin[1],origin[2],radius));
  for k in 1:size(points,1) loop
    if points[k,3]<=upper then
      surface[k,:]:=Shore.skinSurface(points[k,:],candidates);
    end if;
  end for;
  annotation(Inline=false);
end bedSurface;
