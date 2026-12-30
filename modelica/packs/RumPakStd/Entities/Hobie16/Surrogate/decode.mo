within RumPakStd.Entities.Hobie16.Surrogate;
function decode "Local sail points, rig supports, panel pressure, forces and volumes"
  import dense=Rumoca.NeuralNetworks.dense;
  input Real x[31],field[11],u[18];
  input Trained.Scaling scaling;
  input Trained.Geometry trained;
  output Real data[350];
protected
  constant Integer m=Trained.mainCount,j=m+Trained.jibCount,s=j+Trained.supportCount;
  Real f[79],h[Trained.panelWidth],k[Trained.panelWidth],out[s+95];
algorithm
  f:=features(x,field,u,scaling);
  h:=tanh(dense(f,trained.panelA,trained.panelBiasA[:,1]));
  k:=tanh(dense(h,trained.panelB,trained.panelBiasB[:,1]));
  out:=dense(k,trained.panelC,trained.panelBiasC[:,1]);
  data[1:120]:=dense(out[1:m],trained.mainShape,trained.mainMean[:,1]);
  data[121:192]:=dense(out[m+1:j],trained.jibShape,trained.jibMean[:,1]);
  data[193:255]:=dense(out[j+1:s],trained.supportShape,trained.supportMean[:,1]);
  for i in 1:95 loop
    data[i+255]:=trained.loadScale[i,1]*sinh(max(-7,min(7,out[s+i])));
  end for;
end decode;
