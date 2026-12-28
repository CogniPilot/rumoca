// SPDX-License-Identifier: Apache-2.0
within Rumoca.MultiBodyLie;
record FloatingTree "Imported rigid tree and its independent-coordinate projection"
  parameter Integer bodies(min=1) annotation(Evaluate=true);
  parameter Integer joints(min=0) "Independent joint coordinates" annotation(Evaluate=true);
  parameter Integer physicalEntries(min=1) "Stored entries before applying the mimic constraints"
    annotation(Evaluate=true);
  parameter Integer entries(min=1) "Stored entries in the reduced lower triangle" annotation(Evaluate=true);
  parameter Integer spheres(min=0) "Contact spheres" annotation(Evaluate=true);
  parameter Integer parent[bodies] "Parent-first body tree after merging fixed links" annotation(Evaluate=true);
  parameter Real offset[bodies-1,3](each unit="m");
  parameter Real mount[bodies-1,3,3] "Joint mount to parent rotation";
  parameter Real axis[bodies-1,3] "Joint axes in mount coordinates";
  parameter Real inertia[bodies,6,6] "Spatial inertia about each body origin";
  parameter Real armature[bodies-1](each min=0);
  parameter Real damping[bodies-1](each min=0);
  parameter Integer coordinate[bodies+5] "Independent coordinate for each full velocity coordinate"
    annotation(Evaluate=true);
  parameter Real multiplier[bodies+5] "Scale for each full velocity coordinate";
  parameter Real angleOffset[bodies-1](each unit="rad") "Offset of each full hinge coordinate";
  parameter Integer rowStart[joints+7] "Reduced packed row starts and end sentinel" annotation(Evaluate=true);
  parameter Integer column[entries] "Reduced packed column indices" annotation(Evaluate=true);
  parameter Integer targetSlot[physicalEntries] "Reduced slot for each stored physical inertia entry"
    annotation(Evaluate=true);
  parameter Real multiplicity[physicalEntries] "Two for an off-diagonal physical entry condensed to a diagonal";
  parameter Real initialPosition[joints+7] "Floating pose and independent angles";
  parameter Real jointRange[joints,2](each unit="rad") = zeros(joints,2)
    "Independent hinge limits after intersecting the affine mimic constraints. Equal bounds indicate no limit.";
  parameter Rumoca.MultiBodyLie.Geometry.ConvexColliders selfColliders=
    Rumoca.MultiBodyLie.Geometry.ConvexColliders(
      body=fill(1,0),pair=fill(1,0,2),center=zeros(0,3),bound=zeros(0),sweep=zeros(0),vertices=zeros(0,1,3))
    "Self-collision geometry and filtering";
  parameter Rumoca.MultiBodyLie.LoopClosure.Attachments closures=
    Rumoca.MultiBodyLie.LoopClosure.Attachments(basis=zeros(0,2,3,3)) "Loop attachments in the merged body frames";
  parameter Integer sphereBody[spheres] = fill(1,spheres) annotation(Evaluate=true);
  parameter Real sphereCentre[spheres,3](each unit="m") = zeros(spheres,3);
  parameter Real sphereRadius[spheres](each min=0, each unit="m") = zeros(spheres);
  parameter Integer imuCount(min=0) = 0 annotation(Evaluate=true);
  parameter Integer imuBody[imuCount] = fill(1,imuCount) annotation(Evaluate=true);
  parameter Real imuOffset[imuCount,3] = zeros(imuCount,3) "IMU locations in their link frames";
  parameter Real imuQuaternion[imuCount,4] = fill({1,0,0,0},imuCount) "IMU-to-link rotations";
  parameter Integer opticalCount(min=0) = 0 annotation(Evaluate=true);
  parameter Integer opticalBody[opticalCount] = fill(1,opticalCount) annotation(Evaluate=true);
  parameter Real opticalOffset[opticalCount,3] = zeros(opticalCount,3) "Camera and lidar locations in their link frames";
  parameter Real opticalQuaternion[opticalCount,4] = fill({1,0,0,0},opticalCount) "Camera and lidar housing-to-link rotations";
end FloatingTree;
