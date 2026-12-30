within RumPakStd.Entities.Hobie16.Surrogate;
function contactStep "Sample the local collision system independently of the learned free-sailing map"
  input Real state[47],field[11],u[18],wrench[6];
  input Trained.Scaling scaling;
  input Trained.Dynamics motion;
  output Real next[47];
protected
  Real c,s;
algorithm
  next:=advance(state,field,u,scaling,motion);
  c:=cos(state[3]);
  s:=sin(state[3]);
  next[4]:=next[4]+dt*(c*wrench[1]+s*wrench[2])/205;
  next[5]:=next[5]+dt*(c*wrench[2]-s*wrench[1])/205;
  next[6]:=next[6]+dt*wrench[6]/315;
  next[7]:=next[7]+dt*wrench[3]/205;
  next[8]:=next[8]+dt*(c*wrench[4]+s*wrench[5])/520;
  next[9]:=next[9]+dt*(c*wrench[5]-s*wrench[4])/625;
end contactStep;
