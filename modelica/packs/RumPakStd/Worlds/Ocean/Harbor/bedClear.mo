within RumPakStd.Worlds.Ocean.Harbor;
function bedClear "Conservative clearance from both sand and rocks"
  extends Rumoca.Simulation.Robotics.Fields.SurfaceClear;
algorithm
  clear:=Rumoca.Marine.Sailing.Shore.clearOfShore(origin[1],origin[2],origin[3]-radius,radius);
end bedClear;
