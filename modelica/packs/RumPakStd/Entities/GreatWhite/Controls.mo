// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.GreatWhite;
model Controls
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  extends RumPakStd.GUI.Swimming;
  parameter Control dash(id="burst",label="Burst",bank="Tail",gesture="hold",key="KeyF",inhibitedBy="patrol");
  parameter Readout beat(outputName="cadence",label="Stroke",bank="Tail",displayUnit="Hz",precision=2);
  parameter Readout thrust(outputName="thrust",label="Tail thrust",bank="Tail",displayUnit="N");
end Controls;
