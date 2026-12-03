within Rumoca;
package Simulation "Compose a system and an environment in a common east-north-up frame"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html><p>Redeclare the Environment and PlatformType classes in Scenario. The system supplies the locations at which it needs environmental fields. Both models share Modelica simulation time. Commands, sensors and facility fixtures retain their own types. All positions and elevations are metres relative to the same world datum, with east, north and up positive. Velocities are relative to the world, in m/s.</p></html>"));
end Simulation;
