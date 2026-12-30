within RumPakStd.Worlds.Ocean;
package Harbor "Surveyed seabed, port crane and harbor ecology"
  extends Modelica.Icons.Package;
  constant Real islandPad[3](each unit="m") = StartSites.islandPad
    "Surveyed upper face of the island landing platform, ENU";
  constant Real committeeStation[3](each unit="m")=StartSites.committeeStation
    "Origin of the moored launch at the start, ENU";
  constant Real committeeYaw(unit="rad")=-Modelica.Constants.pi/2;
end Harbor;
