// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humpback;
model Controls
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  extends RumPakStd.GUI.DisplacingSwimmer;
  parameter Control launch(id="breach",label="Breach",bank="Flukes",gesture="hold",key="KeyF",inhibitedBy="patrol");
  parameter Readout breath(outputName="blowhole",label="Blowhole",bank="Flukes",displayUnit="m",precision=1);
  parameter Readout thrust(outputName="thrust",label="Tail thrust",bank="Flukes",displayUnit="N");
  parameter Readout front(outputName="system.front",label="Front bend",bank="Flukes",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout rear(outputName="system.rear",label="Rear bend",bank="Flukes",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout fluke(outputName="system.fluke",label="Fluke feather",bank="Flukes",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout port(outputName="system.port",label="Port flipper",bank="Flukes",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout starboard(outputName="system.starboard",label="Starboard flipper",bank="Flukes",factor=57.295779513,displayUnit="°",precision=1);
end Controls;
