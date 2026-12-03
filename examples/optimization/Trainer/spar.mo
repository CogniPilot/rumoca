// SPDX-License-Identifier: Apache-2.0
within Trainer;
function spar "Symmetric aluminum caps at 30 percent chord with loads transferred from trimmed VLM strips"
  input Real x[:],loads[60,3],alpha;
  input Integer divisions=3 "Beam elements per aerodynamic strip";
  output Real nodes[5*divisions+1,5] "Spar center XYZ, vertical displacement in metres and bending stress in Pa at limit load";
  output Real maxStress,tipRatio,cruiseBend[5*divisions+1];
protected
  Integer n=5*divisions,strip;
  Real d[nDesign]=lower+(upper-lower).*x,span=d[1],h=span/(2*n),stripLift[5]=zeros(5);
  Real ei[n],depth[n],q[n],u[n+1],theta[n+1],moment[n],eta,stress[n],capArea,up[3],down[3];
  Real merit,g[nDesign],info[6],c[nLimits],factor,capRoot,sparDepth;
algorithm
  (merit,g,info,c):=mission(x);
  factor:=max(3.8,c[26]);
  sparDepth:=0.74*(seedThicknessAtSpar*d[5]+d[12])*2*d[2]/(span*(1+d[10]));
  capRoot:=1.5*factor*1157*9.81*span/(8*165e6*sparDepth);
  for j in 1:15 loop
    strip:=1+div(j-1,3);
    stripLift[strip]:=stripLift[strip]+loads[j+15,:]*{-sin(alpha),0,cos(alpha)};
  end for;
  assert(min(stripLift)>0,"Expected positive cruise wing lift on all five strips");
  for i in 1:n loop
    eta:=(i-0.5)/n;
    up:=point(x,1,eta,.30,1);down:=point(x,1,eta,.30,-1);
    depth[i]:=.74*(up[3]-down[3]);
    capArea:=capRoot*(.25+.75*(1-eta)^2);
    ei[i]:=70e9*capArea*depth[i]^2/2;
    q[i]:=factor*1157*9.81/2*stripLift[1+div(i-1,divisions)]/(sum(stripLift)*divisions*h);
  end for;
  (u,theta,moment):=Rumoca.FEA.cantilever(fill(h,n),ei,q);
  for i in 1:n loop stress[i]:=abs(moment[i])*70e9*depth[i]/(2*ei[i]);end for;
  for i in 1:n+1 loop
    nodes[i,1:3]:=point(x,1,(i-1)/n,.30);
    nodes[i,4]:=u[i];nodes[i,5]:=if i<=n then stress[min(n,i)] else 0;
  end for;
  cruiseBend:=u*(2*sum(stripLift)/(factor*1157*9.81));
  maxStress:=max(stress);tipRatio:=u[n+1]/(span/2);
end spar;
