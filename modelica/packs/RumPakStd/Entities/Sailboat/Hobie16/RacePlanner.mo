within RumPakStd.Entities.Sailboat.Hobie16;
model RacePlanner "Three heading knots optimized against four wind scenarios on an established racing leg"
  input Real state[5],current[2],forecast[4,15,2],reference,fromWind;
  input Real previous[3],hasPrevious,exploration[32,3],useMppi;
  output Real plan[3];
  function wrap
    input Real a;
    output Real wrapped;
  algorithm
    wrapped:=atan2(sin(a),cos(a));
  end wrap;
  function limitPlan
    input Real headings[3],reference,fromWind;
    output Real clipped[3];
  protected
    Real side,toward;
  algorithm
    side:=sign(fromWind);
    toward:=min(.24,max(0,abs(fromWind)-1.035));
    for i in 1:3 loop
      clipped[i]:=wrap(reference+side*max(-toward,min(.24,side*wrap(headings[i]-reference))));
    end for;
  end limitPlan;
  function score
    input Real headings[3],reference,fromWind,state[5],current[2],forecast[4,15,2];
    output Real loss;
  protected
    Real clipped[3],cost[4];
  algorithm
    clipped:=limitPlan(headings,reference,fromWind);
    for j in 1:4 loop
      cost[j]:=HobieCoursePrediction.evaluate(state,clipped,forecast[j,:,:],current);
    end for;
    loss:=.8*sum(cost)/4+.2*max(cost);
  end score;
  function optimize
    input Real state[5],current[2],forecast[4,15,2],reference,fromWind,previous[3],hasPrevious,noise[32,3],useMppi;
    output Real headings[3];
  protected
    Real candidates[4,3],best,cost,radius,trial[3],minusCost,plusCost,sampled[32],offset[3];
  algorithm
    candidates[1,:]:=fill(reference,3);
    candidates[2,:]:=fill(reference-sign(fromWind)*min(.24,max(0,abs(fromWind)-1.035)),3);
    candidates[3,:]:=fill(reference+sign(fromWind)*.24,3);
    candidates[4,:]:={previous[i]+.2*wrap(previous[min(i+1,3)]-previous[i]) for i in 1:3};
    headings:=candidates[1,:];
    best:=score(headings,reference,fromWind,state,current,forecast);
    for k in 2:4 loop
      if k<4 or hasPrevious>.5 then
        cost:=score(candidates[k,:],reference,fromWind,state,current,forecast);
        if cost<best then
          headings:=candidates[k,:];
          best:=cost;
        end if;
      end if;
    end for;
    if useMppi>.5 then
      for k in 1:32 loop
        sampled[k]:=score(headings+noise[k,:],reference,fromWind,state,current,forecast);
      end for;
      offset:={wrap(headings[j]-reference) for j in 1:3};
      headings:=Rumoca.Control.Mpc.pathIntegralUpdate(headings,offset,noise,sampled,fill(.36,3),1.4);
    else
      for pass in 1:2 loop
        radius:=if pass==1 then .38 else .16;
        for axis in 1:3 loop
          trial:={headings[j]-(if j==axis then radius else 0) for j in 1:3};
          minusCost:=score(trial,reference,fromWind,state,current,forecast);
          trial:={headings[j]+(if j==axis then radius else 0) for j in 1:3};
          plusCost:=score(trial,reference,fromWind,state,current,forecast);
          (headings,best):=Rumoca.Control.Mpc.selectCoordinateStep(headings,radius,best,minusCost,plusCost,axis);
        end for;
      end for;
    end if;
    headings:=limitPlan(headings,reference,fromWind);
  end optimize;
equation
  plan=optimize(state,current,forecast,reference,fromWind,previous,hasPrevious,exploration,useMppi);
end RacePlanner;
