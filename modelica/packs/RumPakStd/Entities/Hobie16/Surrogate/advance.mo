within RumPakStd.Entities.Hobie16.Surrogate;
function advance "Advance one trained interval using the current helm and trim commands"
  import dense=Rumoca.NeuralNetworks.dense;
  input Real state[47] "Pose and measured state with 16 recurrent coordinates";
  input Real field[11];
  input Real u[18];
  input Trained.Scaling scaling;
  input Trained.Dynamics trained;
  output Real next[47];
protected
  Real f[79],h[Trained.motionWidth],k[Trained.motionWidth],out[40];
  Real x[28],y[28],learned[24],trim[2];
  Real heading,mid,forward,lateral;
algorithm
  f:=features(state[1:31],field,u,scaling);
  h:=tanh(dense(cat(1,f,state[32:47]),trained.motionA,trained.motionBiasA[:,1]));
  k:=tanh(dense(h,trained.motionB,trained.motionBiasB[:,1]));
  out:=dense(k,trained.motionC,trained.motionBiasC[:,1]);
  x:=state[4:31];
  learned:=trained.carry[:,1] .* cat(1,x[1:6],x[10:27])+
    trained.delta[:,1] .* (dense(f,trained.residual)+out[1:24]);
  for i in 1:6 loop
    y[i]:=max(trained.low[i,1],min(trained.high[i,1],learned[i]));
  end for;
  y[7:9]:=x[7:9]+.5*dt*(x[4:6]+y[4:6]);
  trim:=x[10:11]+.5*dt*(x[12:13]+learned[9:10]);
  y[10:11]:=trim+.15*(learned[7:8]-trim);
  y[12:27]:=learned[9:24];
  if u[9]>.5 then
    y[22]:=slew(x[22],1-abs(u[14]),.7,.5);
  end if;
  if u[8]>.5 then
    y[23]:=slew(x[23],max(.4,min(.88,u[13])),.40,.38);
  end if;
  if u[11]>.5 then
    y[24]:=slew(x[24],u[16],.90,.22);
    y[25]:=slew(x[25],u[17]*2.10,1.8,.22);
  end if;
  if u[3]<.5 then
    y[26]:=x[26]+(u[1]*.54-x[26])*(1-exp(-dt/.2));
    y[27]:=x[27]+dt*.24*u[2];
  end if;
  y[28]:=x[28]+((u[6]-.65)*.18-x[28])*(1-exp(-dt/.22));
  for i in 7:28 loop
    y[i]:=max(trained.low[i,1],min(trained.high[i,1],y[i]));
  end for;
  heading:=state[3]+.5*dt*(x[3]+y[3]);
  mid:=.5*(state[3]+heading);
  forward:=.5*(x[1]+y[1]);
  lateral:=.5*(x[2]+y[2]);
  next:=cat(1,{state[1]+dt*(field[3]+forward*cos(mid)-lateral*sin(mid)),
    state[2]+dt*(field[4]+forward*sin(mid)+lateral*cos(mid)),heading},y,tanh(out[25:40]));
end advance;
