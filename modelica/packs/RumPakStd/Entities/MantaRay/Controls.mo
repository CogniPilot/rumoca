// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.MantaRay;
model Controls
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  extends RumPakStd.GUI.Swimming;
  parameter Control launch(id="breach",label="Breach",bank="Fins",gesture="hold",key="KeyF");
  parameter Readout beat(outputName="cadence",label="Stroke",bank="Fins",displayUnit="Hz",precision=2);
  parameter Readout thrust(outputName="thrust",label="Thrust",bank="Fins",displayUnit="N");
end Controls;
