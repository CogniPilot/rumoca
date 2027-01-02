within;
function bilinearMap
  input Real x[3];
  output Real y[2];
algorithm
  y[1] := x[1]*x[2] + x[3];
  y[2] := x[2]*x[3] - x[1];
end bilinearMap;

block MatchedAD
  parameter Real samplePeriod = 0.01;
  input Real x[3];
  input Real direction[3];
  input Real seed[2];
  output Real y[2](each start=0.0, each fixed=true);
  output Real J[2,3](each start=0.0, each fixed=true);
  output Real tangent[2](each start=0.0, each fixed=true);
  output Real pullback[3](each start=0.0, each fixed=true);
algorithm
  when sample(0.0, samplePeriod) then
    y := bilinearMap(x);
    J := jacobian(bilinearMap(x), x);
    tangent := jvp(bilinearMap(x), x, direction);
    pullback := vjp(bilinearMap(x), x, seed);
  end when;
end MatchedAD;
