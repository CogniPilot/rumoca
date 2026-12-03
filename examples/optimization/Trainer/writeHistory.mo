// SPDX-License-Identifier: Apache-2.0
within Trainer;
impure function writeHistory "Record actual accepted designs from the winning search, including its final iterate"
  input String fileName;
  input Real seed[nDesign],speed;
  input Integer iterations;
  input Real refinedPath[:,nDesign];
  input Integer updates,levels=1,volumeSteps=8;
protected
  constant Integer checkpoints[:]={0,1,2,3,4,6,9,14,22,36,60,100,170,280,460,750,1200,2000,3400,5600,8000,12000,20000,34000,56000,80000};
  Integer steps,count,idx,stage,iteration,passed;
  Real finalDesign[nDesign],value,residual,samples[size(checkpoints,1),nDesign],x[nDesign],g[nDesign],info[6],checks[nLimits];
  Real panels[60,4,3],loads[60,3],gamma[60],d[nDesign],triangles[168,3,3],normal[3],power,alpha,tail;
  Real top[3],bottom[3];
  Real s,profile[3],root[3],chord;
  Real bend[16],flex[8],nodes[16,5];
  Real v[3],cp[168];
  Integer nextPanel[60],trailing[20];
  Boolean appendFinal;
algorithm
  (finalDesign,value,residual,steps,samples,count):=minimize({speed},seed,zeros(nDesign),ones(nDesign),iterations,checkpoints=checkpoints);
  appendFinal:=checkpoints[count]<>steps;
  for k in 1:count+(if appendFinal then 1 else 0)+updates loop
    Modelica.Utilities.Streams.print("Aircraft study: Recomputing flow and mesh for checkpoint "+String(k)+" of "+String(count+(if appendFinal then 1 else 0)+updates));
    if k<=count then
      x:=samples[k,:]; iteration:=checkpoints[k];stage:=0;
    elseif appendFinal and k==count+1 then
      x:=finalDesign;iteration:=steps;stage:=0;
    else
      idx:=k-count-(if appendFinal then 1 else 0);
      x:=refinedPath[idx,:];iteration:=idx;stage:=1;
    end if;
    (power,alpha,tail,panels,loads,gamma,bend,flex,nodes):=flexibleTrim(x,speed);
    (value,g,info,checks):=mission(x,speed);
    if stage==1 then
      (value,g,info,checks):=mission(x,speed,power-info[1]);
    end if;
    passed:=sum({if sense[j]*(checks[j]-limits[j])<=0 then 1 else 0 for j in 1:nLimits});
    writeRow(fileName,"frame",cat(1,{stage,iteration,power,info[1],info[2],passed,alpha},lower+(upper-lower).*x));
    d:=lower+(upper-lower).*x;
    writeStreamlines(fileName,"frameFlow",panels,gamma,speed*{cos(alpha),0,sin(alpha)},d[1],d[3]);
    v:=speed*{cos(alpha),0,sin(alpha)};
    (panels,nextPanel,trailing):=lattice(x,tail,bend=bend);
    writeWake(fileName,panels,{v for j in 1:60},v,speed,nextPanel,trailing,8,finalOnly=true);
    writeVolume(fileName,x,tail,v,volumeSteps,levels,bend);
    writeRow(fileName,"fieldSpeed",{speed});
    for j in 1:60 loop
      normal:=0.5*cross(panels[j,3,:]-panels[j,1,:],panels[j,4,:]-panels[j,2,:]);
      writeRow(fileName,"wing",cat(1,panels[j,1,:],panels[j,2,:],panels[j,3,:],panels[j,4,:],{loads[j,:]*normal/(normal*normal),gamma[j]}));
    end for;
    writeStructure(fileName,"frameSolid","frameSpar",x,tail,bend,flex,nodes);
    triangles:=body(x);
    cp:=Rumoca.CFD.sourcePanelPressure(triangles,v);
    for j in 1:size(triangles,1) loop
      writeRow(fileName,"hull",cat(1,triangles[j,1,:],triangles[j,2,:],triangles[j,3,:],{cp[j]}));
    end for;
    root:=point(x,1,0,0);chord:=(point(x,1,0,1)-root)*{1,0,0};
    for j in 1:size(knots,1) loop
      top:=(point(x,1,0,knots[j],1)-root)/chord;
      bottom:=(point(x,1,0,knots[j],-1)-root)/chord;
      writeRow(fileName,"knot",{knots[j],top[3],bottom[3],aftMode[j],sparMode[j]});
    end for;
    for j in 0:48 loop
      s:=(1-cos(3.141592653589793*j/24))/2;
      profile:=(point(x,1,0,s,if j<=24 then 1 else -1)-root)/chord;
      writeRow(fileName,"section",{profile[1],profile[3]});
    end for;
  end for;
end writeHistory;
