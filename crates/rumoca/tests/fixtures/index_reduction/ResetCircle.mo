model ResetCircle
  Real q[2](start={1,0});
  Real v[2](start={0,1});
  Real lambda;
  Real held(start=0, fixed=true);
  output Real twice;
  output Real shifted;
initial equation
  q[2]=0;
  v[2]=1;
equation
  der(q)=v;
  der(v)=lambda*q;
  q*q=1;
  der(held)=1;
  twice=2*held;
  shifted=held+q[1];
  when time >= 0.25 then
    reinit(held, 2);
  end when;
  annotation(experiment(StopTime=2,Tolerance=1e-8,Interval=0.01));
end ResetCircle;
