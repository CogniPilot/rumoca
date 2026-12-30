within Rumoca.Marine.Sailing;
function hangingLine "Gravity catenary sampled at equal arc lengths from lead to clew"
  input Real span[3] "Lead to clew vector in the body frame";
  input Real up[3] "Unit vector opposite gravity in the same frame";
  input Real paid "Unstretched length available to the fall";
  input Integer count(min=2);
  output Real points[count,3];
  output Real endLoad[3] "Reaction on the clew per unit weight per metre, before elastic limiting";
protected
  Real rise,horizontal[3],run,projected,ratio,q,a,s0,s,u,along,origin,lift;
  Boolean taut,vertical;
algorithm
  rise:=span*up;
  horizontal:=span-rise*up;
  run:=sqrt(horizontal*horizontal);
  projected:=sqrt(max(0,paid^2-rise^2));
  taut:=projected<=run+.00001;
  vertical:=run<.00001;
  // Vertical limit. Both legs hang on the same gravity line.
  s0:=.5*(rise-paid);
  q:=1;
  a:=0;
  lift:=0;
  if not taut and not vertical then
    // With q = run/(2a), log(sinh(q)/q) is monotone and convex.
    // The small-sag estimate is an upper bound. A logarithmic starting
    // value keeps exponentials in range on nearly vertical runs.
    ratio:=log(projected/run);
    q:=if ratio<1 then sqrt(6*ratio) else ratio+log(4*(ratio+1));
    for iteration in 1:5 loop
      q:=q-(log(sinh(q)/q)-ratio)/(1/tanh(q)-1/q);
    end for;
    a:=run/(2*q);
    s0:=.5*(rise/tanh(q)-paid);
    lift:=sign(s0)*log((abs(s0)+sqrt(a^2+s0^2))/a);
  end if;
  origin:=sqrt(a^2+s0^2);
  endLoad:=if taut then -.5*paid*up elseif vertical then -(s0+paid)*up
    else -horizontal/(2*q)-(s0+paid)*up;
  points:=zeros(count,3);
  points[count,:]:=span;
  for i in 2:count-1 loop
    u:=(i-1)/(count-1);
    s:=s0+u*paid;
    if taut then
      points[i,:]:=u*span;
    elseif vertical then
      points[i,:]:=u*horizontal+(abs(s)-origin)*up;
    else
      along:=(sign(s)*log((abs(s)+sqrt(a^2+s^2))/a)-lift)/(2*q);
      points[i,:]:=along*horizontal+(sqrt(a^2+s^2)-origin)*up;
    end if;
  end for;
end hangingLine;
