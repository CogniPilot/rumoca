// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model MeshPlaneWitnessTests "Terrain support of a rotated body hull and a rounded segment"
  Real point[3],rounded[3],gap,roundedGap;
  Real contactPoint[2,3],contactGap[2],minimumGap;
  Integer contactBody[2],contactCount;
  Real packedPoint[2,3],packedGap[2],packedMinimumGap;
  Integer packedBody[2],packedCount;
  Real height(start=0.3,fixed=true);
equation
  der(height)=0;
  (point,gap)=Collision.MeshPlane.roundedHullWitness(
    {{-0.4,0,0},{0.2,0,0},{0,0.3,0}},{1,2,height},
    {{0,0,-1},{0,1,0},{1,0,0}},{0,0,1},0,0);
  (rounded,roundedGap)=Collision.MeshPlane.roundedHullWitness(
    {{-0.4,0,0},{0.2,0,0}},{1,2,height},
    {{0,0,-1},{0,1,0},{1,0,0}},{0,0,1},0.05,0.08);
  assert(max(abs(point-{1,2,-0.1}))<1e-10 and abs(gap+0.1)<1e-10,
    "Select the lowest world-space vertex of the rotated body");
  assert(max(abs(rounded-{1,2,-0.18}))<1e-10 and abs(roundedGap+0.13)<1e-10,
    "Inflate the segment by its radius along the terrain normal");
  (contactPoint,contactGap,contactBody,contactCount,minimumGap) = Collision.MeshPlane.roundedHullContacts(
    zeros(4,1,3),{1,2,3,4},zeros(4,3),fill(0.5,4),fill(0.5,4),
    {{1,0,0.3},{2,0,0.2},{3,0,0.2},{4,0,-0.5}},
    fill(identity(3),4),{0,0,1},0,0,2,-0.9);
  assert(contactCount==2 and contactBody[1]==4 and contactBody[2]==2,
    "Keep the deepest hull witnesses in stable order at capacity");
  assert(max(abs(contactGap-{-0.9,-0.3}))<1e-10 and abs(minimumGap+1)<1e-10 and
    max(abs(contactPoint[1,:]-{4,0,-1}))<1e-10,
    "Limit reported penetration without changing the witness point or reset clearance");
  (packedPoint,packedGap,packedBody,packedCount,packedMinimumGap) = Collision.MeshPlane.roundedHullContacts(
    zeros(1,1,3),{1,2,3,4},zeros(4,3),fill(0.6,4),fill(0.5,4),
    {{1,0,0.3},{2,0,0.2},{3,0,0.2},{4,0,-0.5}},
    fill(identity(3),4),{0,0,1},0,0,2,-0.9,
    {{0,0,0},{0,0,0.1},{0,0,0},{0,0,0},{0,0,0},{0,0,0}},{1,2,4,5,6});
  assert(packedCount==contactCount and packedBody[1]==contactBody[1] and packedBody[2]==contactBody[2] and
    max(abs(packedPoint-contactPoint))<1e-10 and max(abs(packedGap-contactGap))<1e-10 and
    abs(packedMinimumGap-minimumGap)<1e-10,
    "Packed hull ranges produce the same witnesses and ordering as padded hulls");
  annotation(experiment(StopTime=0.01,Interval=0.01));
end MeshPlaneWitnessTests;
