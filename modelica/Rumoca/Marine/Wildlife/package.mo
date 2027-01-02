within Rumoca.Marine;
package Wildlife "Contact geometry and loads for articulated marine animals"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.Marine.Wildlife.skinFrames\">skinFrames</a> to transform
body-local samples into neutral joint frames for a given pose. Pass the same animal
selection and those transforms to
<a href=\"modelica://Rumoca.Marine.Wildlife.skinContact\">skinContact</a>. It tests a
sphere against the convex parts and returns a body-frame normal and signed clearance.</p>
</html>"));
end Wildlife;
