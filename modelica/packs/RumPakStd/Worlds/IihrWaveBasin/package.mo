within RumPakStd.Worlds;
package IihrWaveBasin "IIHR wave basin with six synchronous plungers and the ONR Tumblehome"
  extends Modelica.Icons.Package;
  constant Modelica.Units.SI.Length defaultDepth=OnrTumblehome.Trial.waterDepth "Still-water depth above the basin floor";
  annotation(Documentation(info="<html><p>Basin supplies still water for one visiting platform. World runs the ONR towing trial with the ship, wave train and wake. Choose World as the environment to sample the ship's wake from a second platform.</p></html>"));
end IihrWaveBasin;
