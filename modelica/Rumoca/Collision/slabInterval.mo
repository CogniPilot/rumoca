within Rumoca.Collision;
function slabInterval "Parametric ray interval inside a rectangular box; hi < lo means miss"
  input Real origin[3],direction[3],lower[3],upper[3],parallelTolerance;
  output Real lo,hi;
protected
  Real a,b;
algorithm
  lo:=-1e6;hi:=1e6;
  for k in 1:3 loop
    if abs(direction[k])<parallelTolerance then
      if origin[k]<lower[k] or origin[k]>upper[k] then hi:=-1e6;end if;
    else
      a:=(lower[k]-origin[k])/direction[k];b:=(upper[k]-origin[k])/direction[k];
      lo:=max(lo,min(a,b));hi:=min(hi,max(a,b));
    end if;
    if hi<lo then break;end if;
  end for;
end slabInterval;
