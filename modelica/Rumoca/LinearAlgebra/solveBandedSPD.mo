// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra;
function solveBandedSPD "Cholesky solve in lower-band storage, O(n b^2) factorization for half-bandwidth b"
  input Real band[:,:] "band[i,1+i-j] = A[i,j] for j <= i; diagonal in column 1";
  input Real rhs[size(band,1),:];
  output Real x[size(rhs,1),size(rhs,2)]=rhs;
  output Boolean ok=false;
protected
  Integer n=size(band,1),b=size(band,2)-1;
  Real factor[size(band,1),size(band,2)]=band,pivot;
algorithm
  assert(n>0 and b>=0,"Expected at least one diagonal entry");
  for i in 1:n loop
    for j in max(1,i-b):i loop
      pivot:=band[i,1+i-j];
      for k in max(1,i-b):j-1 loop
        pivot:=pivot-factor[i,1+i-k]*factor[j,1+j-k];
      end for;
      if j==i then
        if not (pivot>0) then x:=zeros(n,size(rhs,2));return;end if;
        factor[i,1]:=sqrt(pivot);
      else
        factor[i,1+i-j]:=pivot/factor[j,1];
      end if;
    end for;
    for j in max(1,i-b):i-1 loop x[i,:]:=x[i,:]-factor[i,1+i-j]*x[j,:];end for;
    x[i,:]:=x[i,:]/factor[i,1];
  end for;
  for i in n:-1:1 loop
    for j in i+1:min(n,i+b) loop x[i,:]:=x[i,:]-factor[j,1+j-i]*x[j,:];end for;
    x[i,:]:=x[i,:]/factor[i,1];
  end for;
  ok:=true;
end solveBandedSPD;
