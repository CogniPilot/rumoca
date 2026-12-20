model AncestryRoute
  constant Integer starts[9] = {1,2,4,7,11,16,22,29,37};
  constant Integer columns[36] = {
    1, 1,2, 1,2,3, 1,2,3,4, 1,2,3,4,5, 1,2,3,4,5,6,
    1,2,3,4,5,6,7, 1,2,3,4,5,6,7,8
  };
  input Integer runtimeColumns[36];
  input Real mass[36];
  input Real rhs[8];
  output Real specialized[8];
  output Boolean specializedOk;
  output Real generic[8];
  output Boolean genericOk;
equation
  (specialized, specializedOk) = TreeInertia.solve(mass, rhs, starts, columns);
  (generic, genericOk) = TreeInertia.solve(mass, rhs, starts, runtimeColumns);
end AncestryRoute;
