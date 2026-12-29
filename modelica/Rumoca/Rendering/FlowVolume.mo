// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
record FlowVolume "Body-fixed sampling box for an emitting or condensing flow"
  String entity "Fully qualified class name";
  Integer kind "EarthView material index, 0 exhaust, 1 condensation, 3 vortex, 4 burner";
  String drive "Normalized Modelica output";
  Boolean fleet=false "Present this volume on other aircraft in the same simulation";
  Real gain=1.0;
  String stopAt="" "Optional event timestamp, negative before activation";
  Real minEyeDistance(unit="m")=0.0;
  Real forward(unit="m") "Body coordinates of the anchor";
  Real left(unit="m")=0.0;
  Real up(unit="m")=0.0;
  Real anchor=0.0 "0 at centre, 0.5 at forward face";
  Real length(unit="m");
  Real height(unit="m");
  Real width(unit="m") "Negative for a mirrored sampling frame";
  String lengthDrive="" "Normalized extension output";
  Real lengthGain(unit="m")=0.0;
  String spreadDrive="" "Output adjusting the height and width";
  Real spreadLimit=1.0;
  Real spreadGain(unit="m")=0.0;
end FlowVolume;
