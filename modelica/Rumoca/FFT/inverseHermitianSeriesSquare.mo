within Rumoca.FFT;
function inverseHermitianSeriesSquare "Synthesize a real series from a square Hermitian spectrum"
  input Real realPart[:,:] "Real coefficients, with the Nyquist row zero";
  input Real imagPart[size(realPart,1),size(realPart,2)] "Imaginary coefficients";
  output Real values[size(realPart,1),size(realPart,2)] "Unnormalized real inverse";
protected
  Integer n=size(realPart,1);
  constant Real pi=Modelica.Constants.pi;
  Real rowsR[n,n],rowsI[n,n],lineR[n],lineI[n];
  Integer order[n]={Rumoca.FFT.bitReversedIndex(i,n) for i in 1:n};
  Real cosine[n]={cos(2*pi*i/n) for i in 0:n-1};
  Real sine[n]={sin(2*pi*i/n) for i in 0:n-1};
algorithm
  assert(n>0 and n==size(realPart,2), "inverseHermitianSeriesSquare needs a nonempty square grid");
  if n==1 then
    values:=realPart;
    return;
  end if;
  rowsR:=realPart;
  rowsI:=imagPart;
  // Conjugate rows remain paired after the east-axis inverse.
  for row in 1:div(n,2) loop
    (lineR,lineI):=Rumoca.FFT.radixTwo(rowsR[row,:],rowsI[row,:],cosine,sine,order,false);
    rowsR[row,:]:=lineR;
    rowsI[row,:]:=lineI;
    if row>1 then
      rowsR[n+2-row,:]:=lineR;
      rowsI[n+2-row,:]:=-lineI;
    end if;
  end for;
  // One complex inverse recovers each pair of real columns.
  for col in 1:2:n loop
    (lineR,lineI):=Rumoca.FFT.radixTwo(rowsR[:,col]-rowsI[:,col+1],
      rowsI[:,col]+rowsR[:,col+1],cosine,sine,order,false);
    values[:,col]:=lineR;
    values[:,col+1]:=lineI;
  end for;
  annotation(Documentation(info="<html>
<p>Use a square power-of-two grid with the Nyquist row zero. The
coefficients are in frequency order and include their normalization,
as in a Fourier series. The sum is real because opposite coefficients
are conjugates.</p>
</html>"));
end inverseHermitianSeriesSquare;
