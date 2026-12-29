within RumPakStd.Entities.BostonWhaler190;
model Controls
  extends RumPakStd.GUI.Powerboat;
  parameter Rumoca.GUI.Paths sections(pointArray="system.sections",strips=4,knots=2,
    layer="hullSections",caption="Flotation cell",color=4835811,alternate=9883325);
  parameter Rumoca.GUI.Paths reaction(pointArray="system.loads",layout="vectors",strips=4,
    layer="showLoads",caption="Buoyancy",names="Port bow,Starboard bow,Port stern,Starboard stern",
    readings="system.strength",displayUnit="N",color=8183807,alternate=8183807);
  parameter Rumoca.GUI.Paths waterline(pointArray="system.waterline",strips=2,knots=2,
    layer="pontoons",caption="Cell water samples",names="Port water,Starboard water",color=16767903,alternate=16767903);
end Controls;
