function packedOrIdentity
  input Real factor[10];
  input Integer columns[10];
  input Integer ends[4];
  input Real inverse[4];
  input Real rhs[4];
  input Boolean solve;
  output Real result[4];
algorithm
  if solve then
    result := BLAS.solveLD(factor, columns, ends, inverse, rhs);
  else
    result := rhs;
  end if;
end packedOrIdentity;

model PackedRoute
  constant Integer columns[10] = {1,1,2,1,2,3,1,2,3,4};
  constant Integer ends[4] = {1,3,6,10};
  input Integer runtimeColumns[10];
  input Boolean solve;
  input Real factor[10];
  input Real inverse[4];
  input Real rhs[4];
  output Real specialized[4];
  output Real generic[4];
equation
  specialized = packedOrIdentity(factor, columns, ends, inverse, rhs, solve);
  generic = packedOrIdentity(factor, runtimeColumns, ends, inverse, rhs, solve);
end PackedRoute;
