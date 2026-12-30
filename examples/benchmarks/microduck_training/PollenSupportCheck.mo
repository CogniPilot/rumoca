// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
model PollenSupportCheck "Velocity2 graph support and ordered fallback at cell boundaries"
  import P = PollenConvex;

  function check
    input Integer n;
    output Real passed;
  protected
    Integer tag, mask, complete, pair, graph[4,4];
    Real vertex[4,3], d[3], prism[6,3], pairHit[8], witness[33], center[3];
  algorithm
    assert(n == 4,"Test uses four vertices");
    vertex := {{1.0,0,0},{0.0,1,0},{0.0,-1,0},{1.0,0,1}};
    graph := {{2,3,1,-1},{3,0,2,-1},{3,0,1,-1},{0,1,2,-1}};
    tag := 1+32768*(2+32768*(3+32768*32767));
    assert(P.supportCode(tag,0) == 1 and P.supportCode(tag,1) == 2 and
      P.supportCode(tag,2) == 3 and P.supportCode(tag,3) == 32767,
      "A packed dictionary code lost bits");
    assert(P.supportCell(zeros(3)) < 0 and P.supportCell({1e-7,0,0}) < 0 and
      P.supportCell({1e6,0,0}) < 0,"Uncertified scales must retain the original walk");
    assert(P.supportCell({1.0,1,1}) == 16777215 and P.supportCell({-1.0,-1,-1}) == 16777216 and
      P.supportCell({0.0,0,-1}) == 5*4096*4096+2048*4096+2048,
      "Chart tie order, sign or clamping changed");

    mask := 63;
    complete := 64*(1+8192*(2+8192*(3+8192*n)))+mask;
    d := {1.0,0,0};
    assert(P.certified(d,vertex,0) < 0 and P.certified(d,vertex,64*n) == n-1,
      "Disabled and singleton cells use different sentinels");
    assert(P.certified(d,vertex,complete) < 0 and P.walk(d,vertex,graph,0) == 3 and
      P.walk(d,vertex,graph,3) == 0,"A score tie must retain cache-dependent order");
    pair := 64*(1+8192*2);
    assert(P.certified(d,vertex,pair) < 0 and P.certified(d,vertex,pair+1) == 0,
      "The larger score alone cannot eliminate a non-neighbor");
    assert(P.certified({0.0,0,1},vertex,complete) == 3 and
      P.certified({0.0,-1,0},vertex,complete) == 2 and
      P.certified({0.0,1,0},vertex,complete) == 1,
      "An edge bit or one-based vertex field has moved");
    prism := {{0.0,0,-1},{1.0,0,-1},{0.0,1,-1},{0.0,0,0},{1.0,0,0},{0.0,1,0}};
    center := {0.25,0.25,-0.5};
    pairHit := P.pairSupport({0.0,0,-1},center,zeros(3),identity(3),identity(3),prism,
      vertex,fill(-1,0,1),graph,{-1,-1},1);
    assert(pairHit[1] == -2 and pairHit[2] == 3 and pairHit[3] == 0 and pairHit[5] == -1,
      "Prism support must take the first bottom vertex and walk only the right graph");
    pairHit := P.pairSupport({0.0,0,1},center,zeros(3),identity(3),identity(3),prism,
      vertex,fill(-1,0,1),graph,{-1,-1},1);
    assert(pairHit[1] == -3 and pairHit[5] == 0,"The upward prism feature changed");
    witness := P.ccd(center,center,identity(3),identity(3),prism,vertex,
      fill(-1,0,1),graph,1e-6,1);
    assert(witness[1] == 0 and witness[2] == center[1] and witness[7] == center[3] and
      witness[9] == 1,"Coincident centers must retain both prism witnesses");
    passed := 1.0;
  end check;

  output Real verified = check(4);
end PollenSupportCheck;
