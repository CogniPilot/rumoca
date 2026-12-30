// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humpback;
model Controls
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  extends RumPakStd.GUI.Swimming;
  parameter Control launch(id="breach",label="Breach",bank="Flukes",gesture="hold",key="KeyF",inhibitedBy="patrol");
  parameter Readout breath(outputName="blowhole",label="Blowhole",bank="Flukes",displayUnit="m",precision=1);
  parameter Readout thrust(outputName="thrust",label="Tail thrust",bank="Flukes",displayUnit="N");
end Controls;
