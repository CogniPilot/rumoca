within Rumoca.Simulation;
package Resources "Temporary aliases to Core and Robotics while each owner moves their files; removed before the PR"
  extends Modelica.Icons.Package;
  package Fields
    partial function VectorField = Core.Fields.VectorField;
    partial function ScalarField = Core.Fields.ScalarField;
    function NoWater = Robotics.Fields.NoWater;
    function NoAir = Robotics.Fields.NoAir;
    function NoSurface = Robotics.Fields.NoSurface;
    function NoTerrain = Robotics.Fields.NoTerrain;
  end Fields;
  model World = Core.World;
  model EarthWorld = Robotics.EarthWorld;
end Resources;
