// SPDX-License-Identifier: Apache-2.0
within Trainer;
function verify "Check the design pullback both inside the feasible set and under active penalties"
  output Boolean ok;
protected
  Real x[nDesign],d[nDesign],v,g[nDesign],left,right,step=1e-6,error=0;
  constant Real slope[nDesign]={1,-2,0,0.5,0,2,-1,0,0.3,-0.6,0.2,0.4};
algorithm
  for k in 1:6 loop
    x:=if k==1 then baseline else Rumoca.Optimization.haltonPoint(k,nDesign);
    (v,g):=mission(x,56.59,-0.3,slope);
    for j in 1:nDesign loop
      d:=zeros(nDesign);d[j]:=step;
      left:=mission(x-d,56.59,-0.3-slope*d);right:=mission(x+d,56.59,-0.3+slope*d);
      error:=max(error,abs((right-left)/(2*step)-g[j])/max(1,abs(g[j])));
    end for;
  end for;
  assert(error<2e-6,"Design pullback relative error "+String(error));
  ok:=true;
end verify;
