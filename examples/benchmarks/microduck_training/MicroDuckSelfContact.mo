// SPDX-License-Identifier: Apache-2.0
// Mesh contacts and pyramidal rows adapted from MuJoCo Warp 3.8.1,
// collision_convex.py, constraint.py and support.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model MicroDuckSelfContact "Pollen mesh contacts from current frame, mass and servo state"
  import C = Agibot089ConvexSupport;
  import Frames = Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;
  import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;
  import Rows = Rumoca.Benchmarks.MuJoCo.Warp.ContactRows;
  import Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry.crossProduct;
  import Rumoca.Benchmarks.MuJoCo.Warp.ContactMaterial.implicitPair;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function penetration
    input Real posA[3], posB[3], rotA[3,3], rotB[3,3], boundA[7], boundB[7], a[143,3], b[143,3];
    input Integer graphA[64,13], graphB[64,13];
    input Real tolerance;
    output Real result[33];
  protected
    Real simplex[5,8], seedHull[6,8];
  algorithm
    result := zeros(33);
    if PollenConvex.overlaps(posA,posB,rotA,rotB,boundA,boundB) then
      simplex := PollenConvex.gjk(posA,posB,rotA,rotB,a,b,graphA,graphB,tolerance);
      if simplex[5,1] >= 2 then
        seedHull := PollenConvex.polytope(simplex,posA,posB,rotA,rotB,a,b,graphA,graphB);
        result := PollenConvex.epa(seedHull,posA,posB,rotA,rotB,a,b,graphA,graphB);
      end if;
    end if;
  end penetration;

  function motion
    input Real state[21,26], point[3];
    input Integer body, column;
    output Real velocity[3];
  algorithm
    velocity := zeros(3);
    if Layout.bodyAffects[body,column] then
      velocity := state[column,4:6]+crossProduct(state[column,1:3],
        point-state[Layout.bodyRoot[body],14:16]);
    end if;
  end motion;

  function edges "The shared ancestors contribute to both Jacobians before subtraction"
    input Real state[21,26], contact[14], material[14], velocity[21];
    input Integer body[2], column;
    output Real edge[8];
  protected
    Real difference[3], speed, normal, tangent1, tangent2;
  algorithm
    difference := zeros(3);
    speed := 0;
    if column <= 21 then
      speed := velocity[column];
      difference := motion(state,contact[2:4],body[2],column)-motion(state,contact[2:4],body[1],column);
    end if;
    normal := C.projection(difference,contact[6:8]);
    tangent1 := C.projection(difference,contact[9:11]);
    tangent2 := C.projection(difference,contact[12:14]);
    edge[1] := fusedMultiplyAdd(tangent1,material[2],normal);
    edge[2] := fusedMultiplyAdd(tangent1,-material[2],normal);
    edge[3] := fusedMultiplyAdd(tangent2,material[3],normal);
    edge[4] := fusedMultiplyAdd(tangent2,-material[3],normal);
    edge[5:8] := edge[1:4]*speed;
  end edges;

  function tail
    input Real contact[14], material[14], bodyWeight[17,2], inverseSqrtRatio, stepSize, speed;
    input Integer body[2];
    output Real row[4];
  protected
    Real parameters[3], weight;
  algorithm
    weight := Rows.pyramidalInverseWeight(bodyWeight[body[1],1]+bodyWeight[body[2],1],material[2],
      inverseSqrtRatio);
    parameters := Rows.stiffnessDampingImpedance(material[7:8],material[9:13],contact[1],stepSize,true);
    row[1] := speed;
    row[2] := fusedMultiplyAdd(-parameters[1]*parameters[3],contact[1],-parameters[2]*speed);
    row[3] := 1/max(weight*(1-parameters[3])/parameters[3],1e-15);
    row[4] := 0;
  end tail;

  input Real posA[3] = zeros(3), posB[3] = ones(3);
  input Real quatA[4] = {1,0,0,0}, quatB[4] = {1,0,0,0};
  output Real rotA[3,3] = Frames.rotationMatrix(quatA);
  output Real rotB[3,3] = Frames.rotationMatrix(quatB);
  input Real a[143,3] = zeros(143,3), b[143,3] = zeros(143,3), tolerance = 1e-6;
  input Real boundA[7] = zeros(7), boundB[7] = zeros(7);
  input Integer graphA[64,13] = fill(-1,64,13), graphB[64,13] = fill(-1,64,13);
  output Real pair[33] = penetration(posA,posB,rotA,rotB,boundA,boundB,a,b,graphA,graphB,tolerance);
  input Real normalA[278,3] = zeros(278,3), normalB[278,3] = zeros(278,3);
  input Integer incidenceA[143,13] = fill(0,143,13), incidenceB[143,13] = fill(0,143,13);
  input Integer polygonA[278,20] = fill(0,278,20), polygonB[278,20] = fill(0,278,20);
  output Real points[4,14] = PollenManifold.contacts(pair,posA,posB,rotA,rotB,a,b,normalA,normalB,
    incidenceA,incidenceB,polygonA,polygonB);
  input Integer priority[2] = {0,0}, dimensions[2] = {3,3}, body[2] = {2,6}, column = 1;
  input Real friction[2,3] = ones(2,3), reference[2,2] = ones(2,2);
  input Real impedance[2,5] = ones(2,5), adhesion[2] = zeros(2);
  output Real material[14] = implicitPair(priority,dimensions,friction,reference,impedance,adhesion);
  input Real state[21,26] = zeros(21,26), velocity[21] = zeros(21), contact[14] = zeros(14);
  input Real ratio = 1, stepSize = 0.005, left = 0, right = 0;
  output Real columnValues[8] = edges(state,contact,material,velocity,body,column);
  input Real bodyWeight[17,2] = ones(17,2);
  output Real speed = Rumoca.Benchmarks.MuJoCo.Warp.NewtonLine.addTileComponent(left,right);
  output Real tailValues[4] = tail(contact,material,bodyWeight,ratio,stepSize,speed,body);
end MicroDuckSelfContact;
