// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model MeshPlaneWitnessTests "Terrain support of a rotated body hull and a rounded segment"
  Real point[3],rounded[3],gap,roundedGap;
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
  annotation(experiment(StopTime=0.01,Interval=0.01));
end MeshPlaneWitnessTests;
