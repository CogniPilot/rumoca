within Rumoca.Parsing;
package NumPy "Read standalone NPY arrays and named NPY members of NPZ archives"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html><p>Pass NPY bytes directly, or obtain a named NPY member with Rumoca.Parsing.ZIP.member.
The header retains shape and storage order. Flat values can be indexed using offset. Numeric reads support finite IEEE binary32/64,
boolean and integer types. readCodePoints exposes fixed-width Unicode without any loss of character data.</p></html>"));
end NumPy;
