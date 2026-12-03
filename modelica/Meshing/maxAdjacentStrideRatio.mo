// SPDX-License-Identifier: Apache-2.0
within Meshing;
function maxAdjacentStrideRatio "Maximum nominal width ratio of face-adjacent fluid leaves"
  input Integer stride[:,:,:] "Dyadic fluid leaf widths in finest-grid intervals; zero denotes solid";
  output Integer ratio=1;
protected
  Integer n[3]=size(stride),a,b;
algorithm
  for k in 1:n[3] loop
    for j in 1:n[2] loop
      for i in 1:n[1] loop
        a:=stride[i,j,k];
        if a>0 then
          for axis in 1:3 loop
            b:=if axis==1 then stride[min(i+1,n[1]),j,k] else if axis==2 then
              stride[i,min(j+1,n[2]),k] else stride[i,j,min(k+1,n[3])];
            if b>0 then ratio:=max(ratio,div(max(a,b),min(a,b)));end if;
          end for;
        end if;
      end for;
    end for;
  end for;
end maxAdjacentStrideRatio;
