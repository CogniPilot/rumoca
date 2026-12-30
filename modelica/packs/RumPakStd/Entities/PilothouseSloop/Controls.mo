within RumPakStd.Entities.PilothouseSloop;
model Controls "Pilothouse sloop helm and running rigging"
  extends RumPakStd.GUI.Sailing(sailPage(detail="Vang and sail aerodynamics"),wake(singleBow=true));
  parameter Rumoca.GUI.Control vang(id="vang",label="Vang",gesture="ramp",bank="Sail trim",key="Digit4",negativeKey="Digit3",neutral=.5,gain=.4);
  parameter Rumoca.GUI.Readout vangLoad(outputName="system.vangTension",label="Vang load",bank="Sail trim",displayUnit="N");
end Controls;
