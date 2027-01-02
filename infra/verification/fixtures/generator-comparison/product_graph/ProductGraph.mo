within;
function orderedProducts
  input Real U[3,3];
  input Real V[3,3];
  input Real T[3,3];
  output Real W[3,3];
protected
  Real P[3,3];
algorithm
  P := U * V;
  W := P * T;
  annotation(Inline=false);
end orderedProducts;

block ProductGraph
  parameter Real samplePeriod = 0.01;
  input Real U[3,3];
  input Real V[3,3];
  input Real T[3,3];
  output Real W[3,3](each start=0.0, each fixed=true);
algorithm
  when sample(0.0, samplePeriod) then
    W := orderedProducts(U,V,T);
  end when;
end ProductGraph;
