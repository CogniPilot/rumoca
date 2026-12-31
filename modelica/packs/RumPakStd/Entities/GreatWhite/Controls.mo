// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.GreatWhite;
model Controls
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  extends RumPakStd.GUI.DisplacingSwimmer;
  parameter Control dash(id="burst",label="Burst",bank="Tail",gesture="hold",key="KeyF",inhibitedBy="patrol");
  parameter Readout beat(outputName="cadence",label="Stroke",bank="Tail",displayUnit="Hz",precision=2);
  parameter Readout thrust(outputName="thrust",label="Tail thrust",bank="Tail",displayUnit="N");
  parameter Readout forebodyYaw(outputName="system.forebodyYaw",label="Snout yaw",bank="Tail",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout trunkFlex(outputName="system.trunkFlex",label="Trunk bend",bank="Tail",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout peduncle(outputName="system.peduncle",label="Peduncle sweep",bank="Tail",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout caudal(outputName="system.caudal",label="Tail feather",bank="Tail",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout finAngle(outputName="system.finAngle",label="Pectoral angle",bank="Tail",factor=57.295779513,displayUnit="°",precision=1);
end Controls;
