// SPDX-License-Identifier: Apache-2.0
within Rumoca.Simulation.Robotics;
package SurfaceContactQuery "Evaluate scene witnesses from a supplied articulated pose"
  partial function Query "Contact data at the pose used by the dynamics solve"
    input Rumoca.MultiBodyLie.Geometry.ConvexColliders geometry;
    input Real position[:,3];
    input Real rotation[size(position,1),3,3];
    input Real externalPoint[:,3];
    input Real externalNormal[size(externalPoint,1),3];
    input Real externalGap[size(externalPoint,1)];
    input Integer externalBody[size(externalPoint,1)];
    input Integer externalOther[size(externalPoint,1)];
    input Integer externalCount;
    output Real point[size(externalPoint,1),3];
    output Real normal[size(externalPoint,1),3];
    output Real gap[size(externalPoint,1)];
    output Integer body[size(externalPoint,1)];
    output Integer other[size(externalPoint,1)];
    output Integer count;
  end Query;

  function useExternalInputs "Read contacts supplied by the scene coordinator"
    extends Query;
  algorithm
    point := externalPoint;
    normal := externalNormal;
    gap := externalGap;
    body := externalBody;
    other := externalOther;
    count := externalCount;
  end useExternalInputs;

  function usePlane "Query a fixed plane in the same model as the plant"
    extends Query;
    input Real planeNormal[3] = {0,0,1};
    input Real offset = 0;
    input Real margin(min=0) = 0.003;
    input Real minimumReportedGap = -Modelica.Constants.inf;
  algorithm
    (point,gap,body,count,) := Rumoca.Collision.MeshPlane.roundedHullContacts(geometry.vertices,
      geometry.body,geometry.center,geometry.bound,geometry.sweep,position,rotation,planeNormal,
      offset,margin,size(externalPoint,1),minimumReportedGap,geometry.packedVertices,geometry.vertexStart);
    normal := fill(planeNormal,size(externalPoint,1));
    other := fill(0,size(externalPoint,1));
  end usePlane;
end SurfaceContactQuery;
