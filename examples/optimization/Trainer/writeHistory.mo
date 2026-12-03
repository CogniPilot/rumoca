// SPDX-License-Identifier: Apache-2.0
within Trainer;
impure function writeHistory "Record actual accepted designs from the winning search, including its final iterate"
  input String fileName;
  input Real seed[9],speed;
  input Integer iterations;
  input Real refinedPath[:,9];
  input Integer updates;
protected
  constant Integer checkpoints[:]={0,1,2,3,4,6,9,14,22,36,60,100,170,280,460,750,1200,2000,3400,5600,8000};
  Integer steps,count,idx,stage,iteration,passed;
  Real finalDesign[9],value,residual,samples[size(checkpoints,1),9],x[9],g[9],info[6],checks[nLimits];
  Real panels[60,4,3],loads[60,3],triangles[168,3,3],normal[3],power,alpha,tail;
  Real s,profile[3],root[3],chord;
  Boolean appendFinal;
algorithm
  (finalDesign,value,residual,steps,samples,count):=minimize({speed},seed,zeros(9),ones(9),iterations,checkpoints=checkpoints);
  appendFinal:=checkpoints[count]<>steps;
  for k in 1:count+(if appendFinal then 1 else 0)+updates loop
    if k<=count then
      x:=samples[k,:]; iteration:=checkpoints[k];stage:=0;
    elseif appendFinal and k==count+1 then
      x:=finalDesign;iteration:=steps;stage:=0;
    else
      idx:=k-count-(if appendFinal then 1 else 0);
      x:=refinedPath[idx,:];iteration:=idx;stage:=1;
    end if;
    (power,alpha,tail,panels,loads):=latticePower(x,speed);
    (value,g,info,checks):=mission(x,speed);
    if stage==1 then
      (value,g,info,checks):=mission(x,speed,power-info[1]);
    end if;
    passed:=sum({if sense[j]*(checks[j]-limits[j])<=0 then 1 else 0 for j in 1:nLimits});
    writeRow(fileName,"frame",cat(1,{stage,iteration,power,info[1],info[2],passed,alpha},lower+(upper-lower).*x));
    for j in 1:60 loop
      normal:=0.5*cross(panels[j,3,:]-panels[j,1,:],panels[j,4,:]-panels[j,2,:]);
      writeRow(fileName,"wing",cat(1,panels[j,1,:],panels[j,2,:],panels[j,3,:],panels[j,4,:],{loads[j,:]*normal/(normal*normal)}));
    end for;
    triangles:=body(x);
    for j in 1:size(triangles,1) loop
      writeRow(fileName,"hull",cat(1,triangles[j,1,:],triangles[j,2,:],triangles[j,3,:]));
    end for;
    root:=point(x,1,0,0);chord:=(point(x,1,0,1)-root)*{1,0,0};
    for j in 0:48 loop
      s:=(1-cos(3.141592653589793*j/24))/2;
      profile:=(point(x,1,0,s,if j<=24 then 1 else -1)-root)/chord;
      writeRow(fileName,"section",{profile[1],profile[3]});
    end for;
  end for;
end writeHistory;
