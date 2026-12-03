// SPDX-License-Identifier: Apache-2.0
within Rumoca.Optimization;
partial function boxMinimize "Local minimization with projected gradient, spectral step and Armijo backtracking"
  partial function Objective
    input Real x[:];
    input Real context[:];
    output Real value;
    output Real gradient[size(x,1)];
  end Objective;
  replaceable function evaluate = Objective;
  input Real context[:];
  input Real start[:],lower[size(start,1)],upper[size(start,1)];
  input Integer maxIterations(min=0)=100;
  input Real tolerance(min=0)=1e-6 "Infinity norm of the projected gradient mapping";
  input Integer checkpoints[:]=fill(0,0) "Increasing iteration indices to retain";
  output Real x[size(start,1)],value,residual;
  output Integer iterations=0;
  output Real samples[size(checkpoints,1),size(start,1)]=zeros(size(checkpoints,1),size(start,1));
  output Integer count=0;
protected
  Real gradient[size(x,1)],nextGradient[size(x,1)],trial[size(x,1)],s[size(x,1)],y[size(x,1)];
  Real trialValue,step=1,scale;
  Boolean accepted;
algorithm
  assert(min(upper-lower)>0 and tolerance>0 and maxIterations>=0,"Invalid bounds or termination settings");
  x:={min(upper[j],max(lower[j],start[j])) for j in 1:size(x,1)};
  (value,gradient):=evaluate(x,context);
  for k in 0:maxIterations loop
    if count<size(checkpoints,1) then
      if checkpoints[count+1]==k then
        count:=count+1;
        samples[count,:]:=x;
      end if;
    end if;
    residual:=max({abs(x[j]-min(upper[j],max(lower[j],x[j]-gradient[j]))) for j in 1:size(x,1)});
    if residual<=tolerance or k==maxIterations then break; end if;
    accepted:=false;
    scale:=step;
    for line in 1:32 loop
      trial:={min(upper[j],max(lower[j],x[j]-scale*gradient[j])) for j in 1:size(x,1)};
      s:=trial-x;
      (trialValue,nextGradient):=evaluate(trial,context);
      if trialValue<=value+1e-4*(gradient*s) then
        accepted:=true;
        break;
      end if;
      scale:=0.5*scale;
    end for;
    if not accepted then break; end if;
    y:=nextGradient-gradient;
    step:=if s*y>1e-18 then min(100,max(1e-6,(s*s)/(s*y))) else 1;
    x:=trial;value:=trialValue;gradient:=nextGradient;iterations:=k+1;
  end for;
end boxMinimize;
