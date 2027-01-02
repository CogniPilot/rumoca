// SPDX-License-Identifier: Apache-2.0
within Rumoca.Simulation.Robotics;
package SurfaceContactQuery "Evaluate scene witnesses from a supplied articulated pose"
  partial function Query "Contact data at the pose used by the dynamics solve"
    input Rumoca.Collision.ConvexPairs.ColliderData geometry;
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
    annotation(Documentation(info="<html>
<p>The default plane is horizontal at zero height with upward normal <code>{0,0,1}</code> and
a 0.003 m margin. The row count of <code>externalPoint</code> still sets the output capacity
even though the plane supplies the contact geometry.</p>
</html>"));
  end usePlane;
  annotation(Documentation(info="<html>
<p>Choose <code>useExternalInputs</code> for an existing list of contacts or
<a href=\"modelica://Rumoca.Simulation.Robotics.SurfaceContactQuery.usePlane\">usePlane</a>
for a local ground test. In either case, <code>count</code> tells you how many rows of the
point, normal and gap arrays to read.</p>
</html>"));
end SurfaceContactQuery;
