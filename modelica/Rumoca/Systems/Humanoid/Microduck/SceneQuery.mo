// SPDX-License-Identifier: Apache-2.0
within Rumoca.Systems.Humanoid.Microduck;
package SceneQuery "Pure contact and load queries for one articulated step"
  import A = Rumoca.Systems.Humanoid.Microduck.ArticulatedMechanics;

  partial function Sample
    "Resolve effective contacts and loads from the same state used by the solver"
    input A.Geometry rig;
    input Real position[A.positions] "Start-of-step generalized position";
    input Real velocity[A.dofs] "Start-of-step generalized velocity";
    input Real bodyPosition[A.bodies,3];
    input Real bodyRotation[A.bodies,3,3];
    input Real jointAxis[A.hinges,3];
    input Real gravity[3];
    input Real suppliedPoint[:,3];
    input Real suppliedNormal[size(suppliedPoint,1),3];
    input Real suppliedGap[size(suppliedPoint,1)];
    input Integer suppliedBody[size(suppliedPoint,1)];
    input Integer suppliedCount;
    input Real suppliedEffort[A.dofs];
    output Real point[size(suppliedPoint,1),3] "Effective world-space contact points";
    output Real normal[size(suppliedPoint,1),3] "Unit normals from the fixed surfaces toward the robot";
    output Real gap[size(suppliedPoint,1)] "Signed contact distances";
    output Integer body[size(suppliedPoint,1)] "One-based robot bodies";
    output Integer count "Length of the effective active prefix";
    output Real effort[A.dofs] "Effective external generalized effort";
  end Sample;

  function External "Use the contacts and loads supplied to the standalone plant"
    extends Sample;
  algorithm
    point := suppliedPoint;
    normal := suppliedNormal;
    gap := suppliedGap;
    body := suppliedBody;
    count := suppliedCount;
    effort := suppliedEffort;
  end External;
end SceneQuery;
