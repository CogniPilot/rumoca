within Rumoca.Parsing.NumPy;
record Header "Shape, storage order and element type from an NPY header"
  Integer shape[:];
  Integer first "One-based first data byte";
  String dtype;
  Boolean fortranOrder;
  Integer count "Number of scalar elements";
end Header;
