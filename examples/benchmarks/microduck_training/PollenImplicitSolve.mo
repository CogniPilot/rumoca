// SPDX-License-Identifier: Apache-2.0
model PollenImplicitSolve "Tree solve for the MicroDuck implicit integration matrix"
  import Microduck = RumPakStd.Entities.Humanoid.Microduck.ArticulatedMechanics;
  import Tree = Rumoca.MultiBodyLie.TreeInertia;

  input Real matrix[Microduck.inertiaEntries] = Tree.packLower(identity(Microduck.dofs),
    Microduck.inertiaRowStart,Microduck.inertiaColumn)
    "Lower triangle on the checked ancestry pattern";
  input Real effort[Microduck.dofs] = zeros(Microduck.dofs) "Constrained generalized force";
  output Real acceleration[Microduck.dofs];
protected
  function solve
    input Real matrix[Microduck.inertiaEntries];
    input Real effort[Microduck.dofs];
    output Real acceleration[Microduck.dofs];
  protected
    Boolean accepted;
  algorithm
    (acceleration,accepted) := Tree.solve(
      matrix,effort,Microduck.inertiaRowStart,Microduck.inertiaColumn);
    assert(accepted,"Invalid MicroDuck integration inertia");
  end solve;
equation
  acceleration = solve(matrix,effort);
end PollenImplicitSolve;
