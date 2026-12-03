// SPDX-License-Identifier: Apache-2.0
within Trainer;
function refine "Trust-region model management using freshly trimmed VLM power"
  input Real start[nDesign],speed;
  input Integer budget=40 "Maximum discrepancy Jacobian updates";
  output Real best[nDesign]=start,bestPower;
  output Integer accepted=0;
  output Real path[budget,nDesign]=zeros(budget,nDesign) "Accepted VLM-corrected designs";
protected
  function corrected
    input Real x[:],context[:];
    output Real f,g[size(x,1)];
  algorithm
    (f,g):=mission(x,context[1],context[2]+context[3+nDesign:2+2*nDesign]*(x-context[3:2+nDesign]),context[3+nDesign:2+2*nDesign]);
  end corrected;
  function localSolve
    extends Rumoca.Optimization.boxMinimize(redeclare function evaluate=corrected);
  end localSolve;
  function discrepancy
    input Real x[nDesign],speed;
    output Real delta;
  protected
    Real value,g[nDesign],report[6];
  algorithm
    (value,g,report):=mission(x,speed);
    delta:=latticePower(x,speed)-report[1];
  end discrepancy;
  Real radius=0.12,h=0.002,base,slope[nDesign],plus[nDesign],minus[nDesign],trial[nDesign],power,delta;
  Real merit,g[nDesign],report[6],checks[nLimits],predicted,residual,agreement,lo[nDesign],hi[nDesign];
  Real a,t,panels[60,4,3],f[60,3],gamma[60],bend[16],flex[8];
  Integer iterations;
  Boolean rebuildJacobian=true;
algorithm
  bestPower:=flexibleTrim(best,speed);
  for updateIndex in 1:budget loop
    (merit,g,report):=mission(best,speed);
    base:=bestPower-report[1];
    if rebuildJacobian then
      for j in 1:nDesign loop
        plus:=best;minus:=best;
        plus[j]:=min(1,best[j]+h);minus[j]:=max(0,best[j]-h);
        slope[j]:=(discrepancy(plus,speed)-discrepancy(minus,speed))/(plus[j]-minus[j]);
      end for;
      rebuildJacobian:=false;
    end if;
    lo:={max(0,best[j]-radius) for j in 1:nDesign};
    hi:={min(1,best[j]+radius) for j in 1:nDesign};
    (trial,merit,residual,iterations):=localSolve(cat(1,{speed,base},best,slope),best,lo,hi,1200);
    (merit,g,report):=mission(trial,speed);
    predicted:=report[1]+base+slope*(trial-best);
    (power,a,t,panels,f,gamma,bend,flex):=flexibleTrim(trial,speed);
    delta:=power-report[1];
    (merit,g,report,checks):=mission(trial,speed,delta);
    agreement:=(bestPower-power)/max(1e-6,bestPower-predicted);
    if flex[5]*1.5<=165e6 and flex[6]<=0.075 and power<bestPower and agreement>0.1 and max({sense[i]*(checks[i]/limits[i]-1) for i in 1:nLimits})<=0 then
      rebuildJacobian:=true;
      best:=trial;bestPower:=power;accepted:=accepted+1;path[accepted,:]:=best;
      if agreement>0.75 then radius:=min(0.3,1.5*radius);end if;
    else
      radius:=radius/2;
    end if;
  end for;
end refine;
