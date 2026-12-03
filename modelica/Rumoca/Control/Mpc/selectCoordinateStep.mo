within Rumoca.Control.Mpc;
function selectCoordinateStep "Choose a coordinate-search step from three direct-shooting costs"
  input Real center[:],radius(min=0),centerCost,minusCost,plusCost;
  input Integer axis(min=1,max=size(center,1));
  output Real next[size(center,1)],cost;
algorithm
  next:=center;
  cost:=centerCost;
  if minusCost<cost then
    next[axis]:=center[axis]-radius;
    cost:=minusCost;
  end if;
  if plusCost<cost then
    next[axis]:=center[axis]+radius;
    cost:=plusCost;
  end if;
end selectCoordinateStep;
