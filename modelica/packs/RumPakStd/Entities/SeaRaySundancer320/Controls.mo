within RumPakStd.Entities.SeaRaySundancer320;
model Controls
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  extends RumPakStd.GUI.Powerboat;
  parameter Rumoca.GUI.Paths sections(pointArray="system.sections",strips=12,knots=3,
    layer="hullSections",caption="Buoyancy strip",color=4835811,alternate=9883325);
  parameter Rumoca.GUI.Paths reaction(pointArray="system.loads",layout="vectors",strips=12,
    layer="showLoads",caption="Lift change from design load",readings="system.strength",
    displayUnit="N",color=8183807,alternate=8183807);
  parameter Rumoca.GUI.Paths waterline(pointArray="system.waterline",strips=2,knots=6,
    layer="pontoons",caption="Strip water samples",names="Port water,Starboard water",color=16767903,alternate=16767903);
  parameter Rumoca.GUI.Selector mode(id="driveMode",bank="Helm",label="Steering",key="Digit2",
    options={"Linked drives","Twin-screw pivot","Joystick twist"});
  parameter Readout port(outputName="portRPM",label="Port shaft",bank="Helm",displayUnit="rpm");
  parameter Readout starboard(outputName="starboardRPM",label="Starboard shaft",bank="Helm",displayUnit="rpm");
  parameter Readout available(outputName="twist",label="Pivot authority",bank="Helm",displayUnit="%",factor=100);
  parameter Control level(id="autoTabs",label="Automatic trim",key="Digit3",neutral=1,bank="Trim tabs");
  parameter Control leftTab(id="portTab",label="Port tab",bank="Trim tabs",gesture="ramp",key="KeyI",negativeKey="KeyK",
    inhibitedBy="autoTabs",gain=4,limit=12);
  parameter Control rightTab(id="starboardTab",label="Starboard tab",bank="Trim tabs",gesture="ramp",key="KeyO",negativeKey="KeyL",
    inhibitedBy="autoTabs",gain=4,limit=12);
  parameter Readout leftAngle(outputName="portAngle",label="Port",bank="Trim tabs",displayUnit="°",precision=1);
  parameter Readout rightAngle(outputName="starboardAngle",label="Starboard",bank="Trim tabs",displayUnit="°",precision=1);
end Controls;
