// SPDX-License-Identifier: Apache-2.0
within Trainer;
function choose "Lowest feasible merit among deterministic local searches"
  input Integer starts,iterations;input Real speed,initialDesign[9]=baseline;
  output Real best[9],summary[6],residual;output Integer winner;
protected
  Real seed[9],candidate[9],f,g[9],info[6],constraints[nLimits],bestCost=1e30,r;
  Integer steps;
algorithm
  assert(starts>=1 and iterations>=0,"Invalid search budget");
  winner:=0;
  for i in 1:starts loop
    seed:=if i==1 then initialDesign else Rumoca.Optimization.haltonPoint(i-1,9);
    (candidate,f,r,steps):=minimize({speed},seed,zeros(9),ones(9),iterations);
    (f,g,info,constraints):=mission(candidate,speed);
    if f<bestCost and max({sense[j]*(constraints[j]/limits[j]-1) for j in 1:nLimits})<=0 then
      bestCost:=f;best:=candidate;summary:=info;residual:=r;winner:=i;
    end if;
  end for;
  assert(winner>0,"No feasible candidate at this speed and search budget");
end choose;
