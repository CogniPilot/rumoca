// SPDX-License-Identifier: Apache-2.0
within Trainer;
function refine "Trust-region model management using freshly trimmed VLM power"
  input Real start[9],speed;
  input Integer budget=4 "Maximum discrepancy Jacobian updates";
  output Real best[9]=start,bestPower;
  output Integer accepted=0;
  output Real path[budget,9]=zeros(budget,9) "Accepted VLM-corrected designs";
protected
  function corrected
    input Real x[:],context[:];
    output Real f,g[size(x,1)];
  algorithm
    (f,g):=mission(x,context[1],context[2]+context[12:20]*(x-context[3:11]),context[12:20]);
  end corrected;
  function localSolve
    extends Rumoca.Optimization.boxMinimize(redeclare function evaluate=corrected);
  end localSolve;
  function discrepancy
    input Real x[9],speed;
    output Real delta;
  protected
    Real value,g[9],report[6];
  algorithm
    (value,g,report):=mission(x,speed);
    delta:=latticePower(x,speed)-report[1];
  end discrepancy;
  Real radius=0.12,h=0.002,base,slope[9],plus[9],minus[9],trial[9],power,delta;
  Real merit,g[9],report[6],checks[nLimits],predicted,residual,agreement,lo[9],hi[9];
  Integer iterations;
algorithm
  bestPower:=latticePower(best,speed);
  for updateIndex in 1:budget loop
    (merit,g,report):=mission(best,speed);
    base:=bestPower-report[1];
    for j in 1:9 loop
      plus:=best;minus:=best;
      plus[j]:=min(1,best[j]+h);minus[j]:=max(0,best[j]-h);
      slope[j]:=(discrepancy(plus,speed)-discrepancy(minus,speed))/(plus[j]-minus[j]);
    end for;
    lo:={max(0,best[j]-radius) for j in 1:9};
    hi:={min(1,best[j]+radius) for j in 1:9};
    (trial,merit,residual,iterations):=localSolve(cat(1,{speed,base},best,slope),best,lo,hi,1200);
    (merit,g,report):=mission(trial,speed);
    predicted:=report[1]+base+slope*(trial-best);
    power:=latticePower(trial,speed);
    delta:=power-report[1];
    (merit,g,report,checks):=mission(trial,speed,delta);
    agreement:=(bestPower-power)/max(1e-6,bestPower-predicted);
    if power<bestPower and agreement>0.1 and max({sense[i]*(checks[i]/limits[i]-1) for i in 1:nLimits})<=0 then
      best:=trial;bestPower:=power;accepted:=accepted+1;path[accepted,:]:=best;
      if agreement>0.75 then radius:=min(0.3,1.5*radius);end if;
    else
      radius:=radius/2;
    end if;
  end for;
end refine;
