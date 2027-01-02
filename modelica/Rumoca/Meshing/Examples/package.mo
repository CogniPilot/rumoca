within Rumoca.Meshing;
package Examples "Runnable volume meshing examples"
  extends Modelica.Icons.ExamplesPackage;
  annotation(Documentation(info="<html>
<p>Start with
<a href=\"modelica://Rumoca.Meshing.Examples.FlowAroundCube\">FlowAroundCube</a>. It
constructs all twelve surface triangles in memory and writes a mesh at initialization.
Choose a fresh writable output directory. A box four metres on each side minus the
one-metre cube leaves 63 m³ of fluid, which the model checks before export.</p>
</html>"));
end Examples;
