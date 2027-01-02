within Rumoca.FFT;
function realInverseRadixTwoSquare "Real part of the normalized inverse transform of a square power-of-two spectrum"
  input Real realPart[:,:] "Real part of a square power-of-two spectrum or grid";
  input Real imagPart[size(realPart,1),size(realPart,2)] "Imaginary part";
  output Real z[size(realPart,1),size(realPart,2)];
protected
  Integer n=size(realPart,1);
  constant Real pi=Modelica.Constants.pi;
  Integer order[n]={Rumoca.FFT.bitReversedIndex(i,n) for i in 1:n};
  Integer opposite[n]={1+mod(1-i,n) for i in 1:n};
  Real cosine[n]={cos(2*pi*i/n) for i in 0:n-1};
  Real sine[n]={sin(2*pi*i/n) for i in 0:n-1};
  Integer folded[n]={min(i,opposite[i]) for i in 1:n};
  Real signIm[n]={if i<=div(n,2)+1 then 1 else -1 for i in 1:n};
  Real rowsR[div(n,2)+1,n],rowsI[div(n,2)+1,n],lineR[n],lineI[n];
  Integer partner;
algorithm
  assert(n>0 and n==size(realPart,2), "realInverseRadixTwoSquare needs a nonempty square grid");
  if n==1 then
    z:=realPart;
    return;
  end if;
  // Project onto the Hermitian spectrum of the real elevation. After the
  // east transform, conjugate north rows can be reconstructed exactly.
  for row in 1:div(n,2)+1 loop
    partner:=opposite[row];
    (lineR,lineI):=Rumoca.FFT.radixTwo(
      {.5*(realPart[row,i]+realPart[partner,opposite[i]]) for i in 1:n},
      {.5*(imagPart[row,i]-imagPart[partner,opposite[i]]) for i in 1:n},
      cosine,sine,order);
    rowsR[row,:]:=lineR;rowsI[row,:]:=lineI;
  end for;
  // The inverse transform of A+iB returns two real columns together.
  for col in 1:2:n loop
    (lineR,lineI):=Rumoca.FFT.radixTwo(
      {rowsR[folded[i],col]-signIm[i]*rowsI[folded[i],col+1] for i in 1:n},
      {signIm[i]*rowsI[folded[i],col]+rowsR[folded[i],col+1] for i in 1:n},cosine,sine,order);
    z[:,col]:=lineR/(n*n);z[:,col+1]:=lineI/(n*n);
  end for;
  annotation(Documentation(info="<html>
<p>Pass the full complex spectrum as two square arrays of the same power-of-two side
length. The inverse includes normalization and returns only the real part. Use
<a href=\"modelica://Rumoca.FFT.radixTwoSquare\">radixTwoSquare</a> with <code>inverse =
true</code> to inspect any imaginary component.</p>
</html>"));
end realInverseRadixTwoSquare;
