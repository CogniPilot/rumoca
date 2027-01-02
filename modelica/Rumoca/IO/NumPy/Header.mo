within Rumoca.IO.NumPy;
record Header "Shape, storage order and element type from an NPY header"
  Integer shape[:];
  Integer first "One-based first data byte";
  String dtype;
  Boolean fortranOrder;
  Integer count "Number of scalar elements";
  annotation(Documentation(info="<html>
<p>The shape retains the original axis order. <code>first</code> is a one-based byte position
and <code>count</code> counts scalar values. Use <code>fortranOrder</code> when mapping
subscripts into the flat vector.</p>
</html>"));
end Header;
