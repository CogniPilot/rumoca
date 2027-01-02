// SPDX-License-Identifier: Apache-2.0
within Rumoca.Optimization;
partial function boxMinimize "Local minimization with projected gradient, spectral step and Armijo backtracking"
  partial function Objective "Scalar objective and gradient in design coordinates"
    input Real x[:];
    input Real context[:];
    output Real value;
    output Real gradient[size(x,1)];
    annotation(Documentation(info="<html>
<p>Return a scalar value and one derivative per design variable in the order of
<code>x</code>. The solver passes <code>context</code> unchanged at every evaluation.
For a squared distance to a fixed vector of matching length, the gradient is
<code>2*(x - context)</code>.</p>
</html>"));
  end Objective;
  replaceable function evaluate = Objective
    "Objective implementation evaluated at initial and trial points"
    annotation(Documentation(info="<html>
<p>Redeclare this function when specializing the minimizer. A line search can call it
several times before accepting a point. Return a value and gradient for the same
design vector and context on every call.</p>
</html>"));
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
  annotation(Documentation(info="<html>
<p>This is a partial function. Redeclare <code>evaluate</code> with the
<a href=\"modelica://Rumoca.Optimization.boxMinimize.Objective\">Objective</a>
signature. Set each lower bound strictly below its upper bound. The search clips the
start to the box before evaluating the objective.</p>
<p>The defaults allow 100 updates and use a projected-gradient tolerance of 1e-6. A
failed line search or an iteration limit can end the search above tolerance. Check
<code>residual</code> before treating the point as stationary. Only the first
<code>count</code> rows of <code>samples</code> hold requested checkpoints.</p>
</html>"));
end boxMinimize;
