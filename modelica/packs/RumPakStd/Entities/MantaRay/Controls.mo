// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.MantaRay;
model Controls
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  extends RumPakStd.GUI.DisplacingSwimmer;
  parameter Control launch(id="breach",label="Breach",bank="Fins",gesture="hold",key="KeyF");
  parameter Readout beat(outputName="cadence",label="Stroke",bank="Fins",displayUnit="Hz",precision=2);
  parameter Readout thrust(outputName="thrust",label="Thrust",bank="Fins",displayUnit="N");
  parameter Readout port(outputName="system.portWing",label="Port wing",bank="Fins",factor=57.295779513,displayUnit="°",precision=1);
  parameter Readout starboard(outputName="system.starboardWing",label="Starboard wing",bank="Fins",factor=57.295779513,displayUnit="°",precision=1);
end Controls;
