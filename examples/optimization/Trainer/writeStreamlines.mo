// SPDX-License-Identifier: Apache-2.0
within Trainer;
impure function writeStreamlines "Seed the trimmed wing and tip flow above and below each half-span"
  input String fileName,tag;
  input Real panels[:,4,3],gamma[size(panels,1)],v[3],span,dihedral;
protected
  constant Real stations[10]={-1.03,-0.92,-0.70,-0.46,-0.25,0.25,0.46,0.70,0.92,1.03};
  constant Integer steps=48;
  Real a[3],b[3],radius;
  Real root[size(panels,1),3],tip[size(panels,1),3],core[size(panels,1)],p[3],line[steps+1,3];
  Real dt=10.8/(steps*sqrt(v*v)),y;
algorithm
  for i in 1:size(panels,1) loop
    (a,b,radius):=Rumoca.CFD.VortexLattice.geometry(panels[i,:,:]);
      root[i,:]:=a;tip[i,:]:=b;core[i]:=radius;
  end for;
  for j in 1:size(stations,1) loop
    y:=span*stations[j]/2;
    for layer in 1:2 loop
      p:={-2.4,y,0.55+abs(y)*sin(dihedral)-2.4*v[3]/v[1]+(if layer==1 then -0.42 else 0.48)};
      line:=Rumoca.CFD.VortexLattice.streamline(p,v,root,tip,core,gamma,dt,steps);
      writeRow(fileName,tag,cat(1,{dt},{line[1+div(k-1,3),1+mod(k-1,3)] for k in 1:3*(steps+1)}));
    end for;
  end for;
end writeStreamlines;
