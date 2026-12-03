// SPDX-License-Identifier: Apache-2.0
within Trainer;
function choose "Lowest feasible merit among deterministic local searches"
  input Integer starts,iterations;input Real speed,initialDesign[nDesign]=baseline;
  output Real best[nDesign],summary[6],residual;output Integer winner;
protected
  Real seed[nDesign],candidate[nDesign],f,g[nDesign],info[6],constraints[nLimits],bestCost=1e30,r;
  Integer steps;
algorithm
  assert(starts>=1 and iterations>=0,"Invalid search budget");
  winner:=0;
  for i in 1:starts loop
    seed:=if i==1 then initialDesign else Rumoca.Optimization.haltonPoint(i-1,nDesign);
    (candidate,f,r,steps):=minimize({speed},seed,zeros(nDesign),ones(nDesign),iterations);
    (f,g,info,constraints):=mission(candidate,speed);
    if f<bestCost and max({sense[j]*(constraints[j]/limits[j]-1) for j in 1:nLimits})<=0 then
      bestCost:=f;best:=candidate;summary:=info;residual:=r;winner:=i;
    end if;
  end for;
  assert(winner>0,"No feasible candidate at this speed and search budget");
end choose;
