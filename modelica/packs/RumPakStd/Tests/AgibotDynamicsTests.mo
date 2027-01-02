// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Tests;
package AgibotDynamicsTests "AgiBot dynamics regressions"
  model P1Rig "Check the vendor's two coupled hands and principal frames without running the plant"
    import A3 = RumPakStd.Entities.AgibotA3Ultra;
    import Tree = Rumoca.LinearAlgebra.Sparse.TreeLDL;
    import Projection = Rumoca.LinearAlgebra.Sparse.SymmetricProjection;
    constant Integer parent[69]=Tree.expandRoot(A3.P1System.P1.parent,6);
    constant Integer full[70]=Tree.rowStarts(parent);
    constant Integer row[946]=Tree.rowIndices(full,946);
    constant Integer column[946]=Tree.columnIndices(parent,946,full);
    constant Integer index[69]=A3.P1System.P1.coordinates(cat(1,ones(6),A3.P1System.P1.hinges[:,12]));
    constant Integer reduced[57]=A3.P1System.P1.reducedTree(parent,index,57);
    constant Integer starts[58]=Tree.rowStarts(reduced);
    constant Integer targets[714]=Tree.columnIndices(reduced,714,starts);
    constant Integer slots[946]=A3.P1System.P1.slots(row,column,index,starts);
    constant Real weight[946]=A3.P1System.P1.weights(row,column,index);
    constant Real angles[51,3]=A3.P1System.P1.independentJoints(A3.P1System.P1.hinges,index,51);
    constant Real inertia[64,6,6]=A3.P1System.P1.inertias(A3.P1System.P1.links);
    constant Real mount[63,3,3]=A3.P1System.P1.rotations(A3.P1System.P1.hinges[:,4:7]);
    constant Real sensors[10,4]=A3.P1System.P1.unitQuaternions(A3.P1System.P1.optics[:,4:7]);
    constant Real totalMass=sum(inertia[:,6,6]);
    output Real pelvisI=inertia[1,1,1];
    output Real moment=inertia[1,1,5];
    output Real massKg=totalMass;
    output Real shoulder=mount[6,3,2];
    output Real optical=sensors[1,3];
  equation
    assert(Projection.validMapping(row,column,index,starts,targets,slots,weight) and sum(weight)==960,
      "The projection must preserve every packed entry including the 14 doubled terms");
    assert(index[23]==21 and index[46]==38 and index[69]==57 and abs(angles[15,3]+0.4208)<1e-12,
      "Thumb hinges must use their knuckle angle and the legs retain independent coordinates");
    assert(abs(totalMass-60.00651)<1e-10 and abs(inertia[1,1,5]-0.61948337375)<1e-12 and
      abs(inertia[1,1,1]-0.10179851688195249)<1e-12,
      "The principal-frame conversion must preserve total mass and the pelvis moments");
    assert(abs(mount[6,3,2]-0.08715578715385049)<1e-12 and
      abs(sensors[1,3]-0.342019894888923)<1e-12,
      "Shoulder and depth camera orientations use normalized scalar-first quaternions");
  end P1Rig;

  model DeferredFreeSolve "Evaluate the selected free solver only on fallback"
    import Tree = Rumoca.LinearAlgebra.Sparse.TreeLDL;
    import Dynamics = RumPakStd.Entities.AgibotA3Ultra.ContactDynamics;

    function fallbackOnly
      extends Tree.SolveChecked;
    algorithm
      assert(rhs[1] < 0, "The accepted drive solve must skip the free solver");
      solution := 2*rhs;
    end fallbackOnly;

    function withFallback = Dynamics.acceleration(redeclare function solveFree = fallbackOnly);

    function callDeferredContactSolver
      input Real applied[7];
      input Real driveLimit;
      output Real acceleration[7];
    algorithm
      acceleration := withFallback(
        packed=ones(7),free=zeros(7),starts=1:8,columns=1:7,massRow=1:7,
        coordinate=1:7,multiplier=ones(7),treeParent={0,1},first={1,7},count={6,1},hinges={0,1},
        bodyPosition=zeros(2,3),bodyRotation={identity(3),identity(3)},jointAxis=[0,0,1],
        velocity=zeros(7),externalPoint=zeros(1,3),externalNormal=zeros(1,3),
        externalGap={0},externalBody={1},externalOther={0},externalCount=0,
        friction=0,margin=0,hingePosition={0},jointRange=[0,0],step=0.005,
        driveLimit={driveLimit},driveTarget={100},driveStiffness={1},driveDamping={1},
        applied=applied,
        enableGeometryContact=false,freeAvailable=false);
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
  annotation(Documentation(info="<html>
<p>Use <code>P1Rig</code> to check the imported principal frames and coupled hands.
<code>DeferredFreeSolve</code> checks that the separate free-motion solver runs only on the
fallback path.</p>
</html>"));
end AgibotDynamicsTests;
