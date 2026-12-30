// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.ScubaDiver;
model Controls
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Readout;
  extends RumPakStd.GUI.Swimming;
  parameter Control valve(id="vestValve",label="Inflate or vent",bank="Buoyancy",gesture="axis",key="KeyI",negativeKey="KeyK",inhibitedBy="trim");
  parameter Control jacket(id="trim",label="Neutral trim",bank="Buoyancy",activeLabel="Neutral trim",key="KeyT");
  parameter Control torch(id="lamp",label="Torch",bank="Dive computer",activeLabel="Torch lit",key="KeyL");
  parameter Readout displaced(outputName="volume",label="Vest",bank="Buoyancy",displayUnit="L",precision=2);
  parameter Readout kicks(outputName="kick",label="Kick rate",bank="Buoyancy",displayUnit="Hz",precision=1);
  parameter Readout tank(outputName="remaining",label="Tank",bank="Dive computer",displayUnit="bar");
  parameter Readout pressure(outputName="ambient",label="Ambient",bank="Dive computer",displayUnit="bar",precision=2);
  parameter Readout deep(outputName="maxDepth",label="Max depth",bank="Dive computer",displayUnit="m",precision=1);
  parameter Readout gas(outputName="breathingTime",label="Air to reserve",bank="Dive computer",displayUnit="min");
  parameter Readout ndl(outputName="noStop",label="No-stop time",bank="Dive computer",displayUnit="min");
  parameter Readout stop(outputName="ceiling",label="Ceiling",bank="Dive computer",displayUnit="m",precision=1);
end Controls;
