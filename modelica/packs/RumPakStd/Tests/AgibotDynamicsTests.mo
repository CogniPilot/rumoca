// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Tests;
package AgibotDynamicsTests "AgiBot dynamics regressions"
  model DeferredFreeSolve "Evaluate the selected free solver only on fallback"
    import Tree = Rumoca.MultiBodyLie.TreeInertia;
    import Dynamics = RumPakStd.Entities.AgibotA3Ultra.ContactDynamics;
    import Surface = Rumoca.Simulation.Robotics.SurfaceContactQuery;

    function fallbackOnly
      extends Tree.SolveChecked;
    algorithm
      assert(rhs[1] < 0, "The accepted drive solve must skip the free solver");
      solution := 2*rhs;
    end fallbackOnly;

    function callDeferredContactSolver
      input Real applied[7];
      input Real driveLimit;
      output Real acceleration[7];
    algorithm
      acceleration := Dynamics.acceleration(
        packed=ones(7),free=zeros(7),starts=1:8,columns=1:7,massRow=1:7,
        coordinate=1:7,multiplier=ones(7),treeParent={0,1},first={1,7},count={6,1},hinges={0,1},
        bodyPosition=zeros(2,3),bodyRotation={identity(3),identity(3)},jointAxis=[0,0,1],
        velocity=zeros(7),externalPoint=zeros(1,3),externalNormal=zeros(1,3),
        externalGap={0},externalBody={1},externalOther={0},externalCount=0,
        friction=0,margin=0,hingePosition={0},jointRange=[0,0],step=0.005,
        driveLimit={driveLimit},driveTarget={100},driveStiffness={1},driveDamping={1},
        applied=applied,
        queryScene=function Surface.useExternalInputs(),enableGeometryContact=false,
        freeAvailable=false,solveFree=function fallbackOnly());
    end callDeferredContactSolver;

    Real driven[7];
    Real fallback[7];
  equation
    driven = callDeferredContactSolver(cat(1,{1+time},zeros(6)),200);
    fallback = callDeferredContactSolver(cat(1,{-1-time},zeros(6)),1);
    assert(abs(driven[1]-(1+time)) < 1e-12,
      "The accepted drive solve returns the applied free-axis acceleration");
    assert(abs(fallback[1]+2*(1+time)) < 1e-12,
      "The fallback uses the selected free solver");
  end DeferredFreeSolve;
end AgibotDynamicsTests;
