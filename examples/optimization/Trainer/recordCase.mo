// SPDX-License-Identifier: Apache-2.0
within Trainer;
impure function recordCase "Record one design, its mission checks and independent CFD solutions"
  input String fileName;
  input Integer starts=1,iterations=80000,volumeSteps=8,levels=1;
  input Real speed=56.59,initialDesign[nDesign]=baseline;
  input Boolean useLattice=false;
  input Boolean saveHistory=false;
  input Integer refinementBudget(min=0)=40;
  output Integer complete;
protected
  constant Integer n=60,ns=20,ages=8;
  Real bend[16],flex[8],nodes[16,5];
  Real latticeKW,correction=0,refinedPath[refinementBudget,nDesign]=zeros(refinementBudget,nDesign),seed[nDesign];
  Integer updates=0;
  Real x[nDesign],info[6],r,value,g[nDesign],c[nLimits],a,t,v[3],areaNormal[3],dp;
  Real panels[n,4,3],air[n,3],force[n,3],gamma[n];
  Real triangles[168,3,3],cp[168],d[nDesign];
  Integer winner,nextPanel[n],trailing[ns];
algorithm
  assert(min(initialDesign)>=0 and max(initialDesign)<=1,"Initial shape is outside the geometry box");
  Modelica.Utilities.Streams.print("Aircraft study: Evaluating mission and sizing constraints");
  if iterations==0 and starts==1 then
    x:=initialDesign;r:=0;winner:=1;
  else
    (x,info,r,winner):=choose(starts,iterations,speed,initialDesign);
  end if;
  if useLattice and iterations>0 then
    Modelica.Utilities.Streams.print("Aircraft study: Refining the trimmed vortex lattice");
    (x,latticeKW,updates,refinedPath):=refine(x,speed,refinementBudget);
  end if;
  (latticeKW,a,t,panels,force,gamma,bend,flex,nodes):=flexibleTrim(x,speed);
  (value,g,info):=mission(x,speed);
  if useLattice then correction:=latticeKW-info[1];end if;
  (value,g,info,c):=mission(x,speed,correction);
  assert(iterations==0 or max({sense[j]*(c[j]/limits[j]-1) for j in 1:nLimits})<=0,"No feasible candidate after the lattice check");
  d:=lower+(upper-lower).*x;
  v:=speed*{cos(a),0,sin(a)};air:={v for j in 1:n};
  (panels,nextPanel,trailing):=lattice(x,t,bend=bend);
  writeRow(fileName,"design",d);writeRow(fileName,"checks",c);
  writeRow(fileName,"limits",limits);writeRow(fileName,"sense",sense);
  writeRow(fileName,"mission",cat(1,info,{a,t,speed,r,winner}));
  writeRow(fileName,"vlmPower",{latticeKW,if useLattice then 1 else 0,updates});
  for j in 1:n loop
    areaNormal:=0.5*cross(panels[j,3,:]-panels[j,1,:],panels[j,4,:]-panels[j,2,:]);
    dp:=force[j,:]*areaNormal/(areaNormal*areaNormal);
    writeRow(fileName,"vlm",cat(1,panels[j,1,:],panels[j,2,:],panels[j,3,:],panels[j,4,:],{dp,gamma[j]}));
  end for;
  writeStreamlines(fileName,"flow",panels,gamma,v,d[1],d[3]);
  writeStructure(fileName,"solid","spar",x,t,bend,flex,nodes);
  triangles:=body(x);
  cp:=Rumoca.CFD.sourcePanelPressure(triangles,v);
  for j in 1:size(cp,1) loop
    writeRow(fileName,"body",cat(1,triangles[j,1,:],triangles[j,2,:],triangles[j,3,:],{cp[j]}));
  end for;
  writeWake(fileName,panels,air,v,speed,nextPanel,trailing,ages);
  Modelica.Utilities.Streams.print("Aircraft study: Meshing the bent wing and advancing the volume flow");
  writeVolume(fileName,x,t,v,volumeSteps,levels,bend);
  if saveHistory and iterations>0 then
    seed:=if winner==1 then initialDesign else Rumoca.Optimization.haltonPoint(winner-1,nDesign);
    writeHistory(fileName,seed,speed,iterations,refinedPath,updates,levels,volumeSteps);
  end if;
  complete:=1;
end recordCase;
