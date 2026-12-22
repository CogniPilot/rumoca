within Rumoca.Parsing.NumPy;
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
end offset;
