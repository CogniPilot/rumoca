// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Microduck;
package SceneQuery "Pure contact and load queries for one articulated step"
  import A = RumPakStd.Entities.Microduck.ArticulatedMechanics;

  partial function queryScene
    "Resolve effective contacts and loads from the same state used by the solver"
    input A.Geometry rig;
    input Real position[A.positions] "World translation (m), scalar-first trunk quaternion and hinge angles (rad)";
    input Real velocity[A.dofs] "World linear velocity (m/s), body angular velocity and hinge rates (rad/s)";
    input Real bodyPosition[A.bodies,3](each unit="m") "Link origins in world ENU";
    input Real bodyRotation[A.bodies,3,3](each unit="1") "Link-to-world rotation matrices";
    input Real jointAxis[A.hinges,3](each unit="1") "Revolute joint axes in world ENU";
    input Real gravity[3](each unit="m/s2") "Acceleration due to gravity in world ENU";
    input Real suppliedPoint[:,3](each unit="m") "Supplied contact points in world ENU";
    input Real suppliedNormal[size(suppliedPoint,1),3](each unit="1") "Supplied surface-to-robot normals in world ENU";
    input Real suppliedGap[size(suppliedPoint,1)](each unit="m") "Negative for penetration";
    input Integer suppliedBody[size(suppliedPoint,1)];
    input Integer suppliedCount;
    input Real suppliedEffort[A.dofs] "World force (N), body torque and hinge torques (N.m)";
    output Real point[size(suppliedPoint,1),3](each unit="m") "Effective world-space contact points";
    output Real normal[size(suppliedPoint,1),3](each unit="1") "Unit normals from the surfaces toward the robot in world ENU";
    output Real gap[size(suppliedPoint,1)](each unit="m") "Signed contact distances, negative for penetration";
    output Integer body[size(suppliedPoint,1)] "One-based robot bodies";
    output Integer count "Length of the effective active prefix";
    output Real effort[A.dofs] "Effective world force (N), body torque and hinge torques (N.m)";
  end queryScene;

  function useExternalInputs "Use the contacts and loads supplied to the standalone plant"
    extends queryScene;
  algorithm
    point := suppliedPoint;
    normal := suppliedNormal;
    gap := suppliedGap;
    body := suppliedBody;
    count := suppliedCount;
    effort := suppliedEffort;
  end useExternalInputs;
  annotation(Documentation(info="<html>
<p>Call <code>queryScene</code> at the pose used for one articulated step. Use
<code>useExternalInputs</code> when the surrounding scene has already computed the
corresponding contacts and loads.</p>
</html>"));
end SceneQuery;
