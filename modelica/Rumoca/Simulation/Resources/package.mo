within Rumoca.Simulation;
package Resources "World-level singletons, read through outer (roadmap P1a: fields are Resources)"
  extends Modelica.Icons.Package;

  package Fields "Field function interfaces and the sentinels a world leaves when it lacks a field"
    partial function VectorField "A field vector at an ENU position and time"
      input Real r[3](each unit="m");
      input Real t(unit="s");
      output Real v[3];
    end VectorField;
    partial function ScalarField "A field scalar at an ENU position and time"
      input Real r[3](each unit="m");
      input Real t(unit="s");
      output Real value;
    end ScalarField;
    function NoWater "Sentinel: this world provides no water field"
      extends VectorField;
    algorithm
      assert(false, "this world provides no water field");
      v := zeros(3);
    end NoWater;
    function NoAir "Sentinel: this world provides no air field"
      extends VectorField;
    algorithm
      assert(false, "this world provides no air field");
      v := zeros(3);
    end NoAir;
    function NoSurface "Sentinel: this world provides no water surface"
      extends ScalarField;
    algorithm
      assert(false, "this world provides no water surface");
      value := 0;
    end NoSurface;
    function NoTerrain "Sentinel: this world provides no terrain"
      extends ScalarField;
    algorithm
      assert(false, "this world provides no terrain");
      value := 0;
    end NoTerrain;
  end Fields;

  model World "The world's inner Resources: fields as functions of position and time; each field is a sentinel until a world redeclares it"
    replaceable function water = Fields.NoWater constrainedby Fields.VectorField "Water velocity [m/s]";
    replaceable function air = Fields.NoAir constrainedby Fields.VectorField "Air velocity [m/s]";
    replaceable function surface = Fields.NoSurface constrainedby Fields.ScalarField "Water surface height [m]";
    replaceable function terrain = Fields.NoTerrain constrainedby Fields.ScalarField "Terrain height [m]";
    parameter Modelica.Units.SI.Acceleration g = 9.80665;
  end World;
end Resources;
