within Rumoca.IO.NumPy;
function offset "One-based position in the flat data vector for a Modelica subscript tuple"
  input Header metadata;
  input Integer subscripts[size(metadata.shape,1)];
  output Integer index=1;
protected
  Integer stride=1,axis;
algorithm
  for i in 1:size(subscripts,1) loop
    axis:=if metadata.fortranOrder then i else size(subscripts,1)+1-i;
    assert(subscripts[axis]>=1 and subscripts[axis]<=metadata.shape[axis],"NumPy subscript out of range");
    index:=index+(subscripts[axis]-1)*stride;
    stride:=stride*metadata.shape[axis];
  end for;
  annotation(Documentation(info="<html>
<p>Supply one one-based index per axis. For shape {2,3}, subscripts {2,1} select flat element
4 in C order and element 2 in Fortran order. The result indexes decoded elements, independent
of their byte width.</p>
</html>"));
end offset;
