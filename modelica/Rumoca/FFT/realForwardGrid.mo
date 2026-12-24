within Rumoca.FFT;
function realForwardGrid "Forward DFT of a real grid in full frequency order"
  input Real samples[:,:] "Real samples with a positive, even number of columns";
  output Real re[size(samples,1),size(samples,2)] "Real parts of the full spectrum";
  output Real im[size(samples,1),size(samples,2)] "Imaginary parts of the full spectrum";
protected
  Integer rows=size(samples,1),cols=size(samples,2),bins=div(size(samples,2),2)+1;
  Real rowR[size(samples,1),div(size(samples,2),2)+1],rowI[size(samples,1),div(size(samples,2),2)+1];
  Real halfR[size(samples,1),div(size(samples,2),2)+1],halfI[size(samples,1),div(size(samples,2),2)+1];
  Real wr[size(samples,1)],wi[size(samples,1)];
  Integer oppositeRow[size(samples,1)]={1+mod(1-i,rows) for i in 1:rows};
  Integer oppositeCol[size(samples,2)]={1+mod(1-i,cols) for i in 1:cols};
algorithm
  assert(rows>0 and cols>0 and mod(cols,2)==0, "realForwardGrid needs a nonempty grid with an even number of columns");
  for row in 1:rows loop
    (rowR[row,:],rowI[row,:]):=Rumoca.FFT.realForward(samples[row,:]);
  end for;
  (wr,wi):=Rumoca.FFT.twiddles(rows);
  for col in 1:bins loop
    (halfR[:,col],halfI[:,col]):=Rumoca.FFT.transform(rowR[:,col],rowI[:,col],wr,wi);
  end for;
  re:={{if col<=bins then halfR[row,min(col,oppositeCol[col])]
    else halfR[oppositeRow[row],min(col,oppositeCol[col])] for col in 1:cols} for row in 1:rows};
  im:={{if col<=bins then halfI[row,min(col,oppositeCol[col])]
    else -halfI[oppositeRow[row],min(col,oppositeCol[col])] for col in 1:cols} for row in 1:rows};
  annotation(Documentation(info="<html>
<p>Uses the real FFT on rows and transforms the columns of its
half-spectrum. The omitted bins follow from Hermitian symmetry across both
axes. Rows and columns of the result are in ordinary DFT frequency order.</p>
</html>"));
end realForwardGrid;
