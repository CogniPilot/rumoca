within Rumoca.FFT;
function radixTwoSquare "Complex transform of a square power-of-two grid, with normalized inverse"
  input Real realPart[:,:] "Real part of a square power-of-two spectrum or grid";
  input Real imagPart[size(realPart,1),size(realPart,2)] "Imaginary part";
  input Boolean inverse;
  output Real re[size(realPart,1),size(realPart,2)],im[size(realPart,1),size(realPart,2)];
protected
  Integer n=size(realPart,1);
  constant Real pi=Modelica.Constants.pi;
  Real rowsR[n,n],rowsI[n,n],lineR[n],lineI[n];
  Real normalization,cosine[n],sine[n];
  Integer order[n];
algorithm
  assert(n>0 and n==size(realPart,2), "radixTwoSquare needs a nonempty square grid");
  order:={Rumoca.FFT.bitReversedIndex(j,n) for j in 1:n};
  cosine:={cos(2*pi*j/n) for j in 0:n-1};
  sine:={(if inverse then 1 else -1)*sin(2*pi*j/n) for j in 0:n-1};
  normalization:=if inverse then n*n else 1;
  for row in 1:n loop
    (lineR,lineI):=Rumoca.FFT.radixTwo(realPart[row,:],imagPart[row,:],cosine,sine,order);
    rowsR[row,:]:=lineR; rowsI[row,:]:=lineI;
  end for;
  for column in 1:n loop
    (lineR,lineI):=Rumoca.FFT.radixTwo(rowsR[:,column],rowsI[:,column],cosine,sine,order);
    re[:,column]:=lineR/normalization; im[:,column]:=lineI/normalization;
  end for;
  annotation(Documentation(info="<html>
<p>Supply matching real and imaginary arrays on a nonempty square grid of side
<code>n</code>, a power of two. With <code>inverse = false</code> a constant grid of
ones gives <code>n*n</code> at [1,1] and zero elsewhere. The inverse divides by
<code>n*n</code> across the two dimensions.</p>
</html>"));
end radixTwoSquare;
